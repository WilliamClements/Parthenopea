> {-# LANGUAGE NumericUnderscores  #-}
> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE UnicodeSyntax #-}

Siren
William Clements
December 12, 2022

> module PLib.Music.Siren where
>
> import qualified Codec.Midi              as M
> import Control.DeepSeq ( NFData )
> import Control.Lens hiding ( element, strict )
> import Data.Array.Unboxed
> import qualified Data.Bifunctor          as BF
> import Data.List hiding (transpose)
> import Data.Map.Strict ( Map )
> import qualified Data.Map.Strict         as Map
> import Data.Maybe
> import Data.Ord ( comparing )
> import Data.Text ( Text )
> import qualified Data.Text               as T
> import qualified Data.Vector.Strict      as VB
> import Euterpea.IO.MIDI.MEvent
> import Euterpea.IO.MIDI.MidiIO ( unsafeOutputID )
> import Euterpea.IO.MIDI.Play
> import Euterpea.IO.MIDI.ToMidi2
> import Euterpea.Music
> import PLib.Music.SirenWork
> import PLib.Repro.RenderMidi
> import PLib.SoundFont.Directives
> import PLib.SoundFont.TabSection
> import PLib.SoundFont.Utility
> import System.Random ( mkStdGen, Random(randomR), StdGen )
  
Siren is concerned with Songs and Music ===============================================================================

> allKinds               :: ([InstrumentName], [NPInstrumentName])
> allKinds                                 =
>   (  map toEnum [fromEnum AcousticGrandPiano .. fromEnum Gunshot]
>    , uncurry deriveRange npiPitchRange )
>
> addDur                 :: Dur → [Dur → Music a] → Music a
> addDur durA ns                           =
>   let
>     fun n                                = n durA
>   in
>     line (map fun ns)
>
> grace                  :: Int → Music Pitch → Music Pitch
> grace n (Prim (Note durG p))             = note (est * durG) (trans n p) :+: note ((1 - est) * durG) p
>   where
>     est                :: Rational
>     est
>       | durG < 1/8                       = 1/2
>       | durG > (2*wn)                    = 1/(8*durG)
>       | otherwise                        = 1/8
> grace _ _                                = 
>   invokeError "Can only add a grace note to a note."
>     
> t32                    :: [Music a] → Music a
> t32 notes                                = tempo (3/2) (foldr (:+:) (rest 0) notes)
> metro                  :: Int → Dur → DurT
> metro setting durM                       = 60 / (fromIntegral setting * durM)
>
> metro2                                   = metro 120 qn

note-on data = pair of Velocity and KeyNumber =========================================================================

> data NoteVK                              =
>   NoteVK {
>     vkVel              :: Velocity
>   , vkKey              :: KeyNumber} deriving (Eq, Ord, Show)
>
> goodNoteVK             :: Bool → Velocity → KeyNumber → NoteVK
> goodNoteVK hack volIn pchIn              = NoteVK (safeMidiValue volIn) (safeMidiValue pchIn)
>   where
>     fName                                = "carefulNoteVK"
>
>     safeMidiValue x                      =
>       let
>         x'                               = clip (0, qMidiInt128 - 1) x
>       in
>         profess
>           (hack || x == x')
>           (T.unwords [fName, "wild", T.show (volIn, pchIn), T.show (x, x')])
>           x'
>
> noteVKAsCoords         :: NoteVK → ([Word], [Word])
> noteVKAsCoords notevk                    =
>   (  [fromIntegral notevk.vkKey, fromIntegral notevk.vkVel, 0]
>    , [fromIntegral notevk.vkKey, fromIntegral notevk.vkVel, 1])
  
Extracting passage information from Music1 ============================================================================

> reportSongPassages     :: (VB.Vector PassageNote → [TabSection]) → Music1 → [TabSection]
> reportSongPassages fun                   = go defPContext []
>   where
>     go, reportPassage  :: PContext → [TabSection] → Music1 → [TabSection]
>
>     go _ as (Prim _)                     = as
>
>     go pc as (Modify (Transpose k) m)    = go (pc & pcXpo +~ k) as m
>     go pc as (Modify (Instrument i) m)   = go (pc & pcInst ?~ i) as m
>     go pc as (Modify (Phrase [Dyn (StdLoudness _)]) m) 
>                                          =
>       let
>         suitable                         = mFold (const True) (&&) (\_ _ → False) (\_ _ → False)
>       in
>         if suitable m
>           then as ++ reportPassage pc as m
>           else go pc as m
>     go pc as (Modify _ m)                = go pc as m
>
>     go pc as (m1 :+: m2)                 = go' pc as m1 m2
>     go pc as (m1 :=: m2)                 = go' pc as m1 m2
>     go' pc as m1 m2                      =
>       let
>         as1                              = go pc [] m1  
>         as2                              = go pc [] m2
>       in as ++ as1 ++ as2
>
>     reportPassage pc as m                = as ++ fun (VB.fromList cooked)
>       where
>         cooked         :: [PassageNote]  = 
>           let
>             zipit      :: Int → PassageNote → PassageNote
>             zipit k pn                   =
>               if k == 0
>                 then pn
>                 else pn & ((pnContext . pcInst) .~ Nothing)
>                         . ((pnNad . nadName) .~ Nothing)
>           in
>             zipWith zipit [0..] (feed m [])
>
>         feed           :: Music1 → [PassageNote] → [PassageNote]
>         feed (Prim (Note d (p, nas))) pnIn
>                                          = 
>           let
>             nad                          = slurpNas nas
>             newpn                        = PassageNote pc nad d p
>           in
>              pnIn ++ [newpn | isJust (nad ^. nadName)]         
>         feed (Prim _) as                 = as
>         feed (m1 :+: m2) as              =
>           let
>             as1                          = feed m1 []
>             as2                          = feed m2 []
>           in
>             as ++ as1 ++ as2
>         feed _ _                         = invokeError "unexpected flow"

TODO: adjust loudness output based on "home velocity", which would be passed in from BandPart

> stdTable               :: VB.Vector Velocity
> stdTable                                 = VB.fromList [stdVelocity PPP
>                                                       , stdVelocity PP
>                                                       , stdVelocity P
>                                                       , stdVelocity MP
>                                                       , stdVelocity SF
>                                                       , stdVelocity MF
>                                                       , stdVelocity NF
>                                                       , stdVelocity FF
>                                                       , stdVelocity FFF]
> stdBackTable           :: VB.Vector StdLoudness
> stdBackTable                             = VB.generate qMidiInt128 findIt
>   where
>     findIt velo                          =
>       let
>         bracket                          = VB.findIndex (>= velo) stdTable
>       in
>         maybe FFF toEnum bracket
>
> stdVelocity            :: StdLoudness → Velocity
> stdVelocity loud                         =
>   case loud of
>           PPP  → 40;    PP → 50;   P    → 60
>           MP   → 70;    SF → 80;   MF   → 90
>           NF   → 100;   FF → 110;  FFF  → 120
>
> exaggeratedVelocity    :: StdLoudness → Velocity
> exaggeratedVelocity loud                 =
>   case loud of
>           PPP  → 10;    PP → 24;   P    → 38
>           MP   → 52;    SF → 66;   MF   → 80
>           NF   → 94;   FF → 108;  FFF  → 122
>
> stdLoudness            :: Velocity → StdLoudness  
> stdLoudness velo                         = stdBackTable VB.! velo
>
> showDuration           :: Dur → Text
> showDuration dd
>   | dd == bn                             = "bn"
>   | dd == wn                             = "wn"   
>   | dd == dhn                            = "dhn"
>   | dd == hn                             = "hn"
>   | dd == dqn                            = "dqn"
>   | dd == qn                             = "qn"
>   | dd == den                            = "den"
>   | dd == en                             = "en"
>   | dd == sn                             = "sn"
>   | otherwise                            = T.show dd
>   
> fractionOf             :: StdLoudness → Double → StdLoudness
> fractionOf x doub                        =
>   let
>     velo                                 = round $ doub * fromIntegral (stdVelocity x)
>   in
>     stdLoudness $ clip (0, qMidiInt128 - 1) velo
>
> dim                    :: Rational → Music a → Music a
> dim amt                                  = phrase [Dyn (Diminuendo amt)]
>
> slur                   :: Rational → Music a → Music a
> slur rateS                               = Modify (Phrase [Art (Slurred rateS)])
>
> allPitches             :: Music Pitch
> allPitches                               =
>    foldr ((:+:) . notize) (rest 0) [0..qMidiInt128 - 1]
>    where
>       notize aP                          = note qn (pitch aP)
>
> -- note chordFromArray has the same function body as chord itself
> chordFromArray         :: VB.Vector (Double, Music1) → Music1
> chordFromArray                           = foldr ((:=:) . snd) (rest 0)

This alternate playback function will enable channel manipulation to allow
more than 16 instruments to be used in the source music.

> playDM                 :: (NFData a, ToMusic1 a) ⇒ Maybe Int → Music a → IO ()
> playDM mi                                =
>   playC defParams
>     { strict                             = False
>     , chanPolicy                         = dynamicCP 16 9
>     , devID                              = fmap unsafeOutputID mi
>     , perfAlg                            = map tweeze . perform}                                              
>   where
>     tweeze mev                           = mev{eDur = max 0 (eDur mev - 0.000_001)}

"triad" ===============================================================================================================

> triad                  :: PitchClass → Mode → Pitch → Dur → Music Pitch
> triad key mode base durT                 = chord [n1, n2, n3]
>   where
>     rkP                                  = absPitch (key, snd base - 1)
>     bP                                   = absPitch base
>     ocd                                  = (bP - rkP) `div` 12
>     kP                                   = rkP + (12 * ocd)
>     apD                                  = bP - kP           -- guaranteed to be nonnegative
>
>     is                 :: [AbsPitch]     = offsets2intervals mode2offsets
>
>     n1, n2, n3         :: Music Pitch
>     n1                                   = note durT $ pitch bP
>     n2                                   = note durT $ pitch (bP + head          is)
>     n3                                   = note durT $ pitch (bP + (head . tail) is)
>
>     major                                = [0, 4, 7, 12, 16]
>     minor                                = [0, 3, 7, 12, 15]
>     dimn                                 = [0, 3, 6, 12, 15]
>     sus4                                 = [0, 5, 7, 12, 17]
>     sus2                                 = [0, 2, 7, 12, 14]
>     aug                                  = [0, 4, 8, 12, 16]
>     chrome                               = [0, 1, 2,  3,  4]
>
>     mode2offsets       :: [AbsPitch]
>     mode2offsets
>       | Major                == mode     = major
>       | Minor                == mode     = minor
>       | Ionian               == mode     = major
>       | Dorian               == mode     = minor
>       | Phrygian             == mode     = minor
>       | Lydian               == mode     = major
>       | Mixolydian           == mode     = major
>       | Aeolian              == mode     = minor
>       | Locrian              == mode     = dimn
>       | CustomMode "Sus4"    == mode     = sus4
>       | CustomMode "Sus2"    == mode     = sus2
>       | CustomMode "Dim"     == mode     = dimn
>       | CustomMode "Aug"     == mode     = aug
>       | CustomMode "Chrome"  == mode     = chrome
>       | otherwise                        = invokeError "Requested Mode not supported"
>
>     offsets2intervals  :: [AbsPitch] → [AbsPitch]
>     offsets2intervals os
>       | apD == aI                        = (bI - aI) : [cI - aI]
>       | apD == bI                        = (cI - bI) : [dI - bI]
>       | apD == cI                        = (dI - cI) : [eI - cI]
>       | otherwise                        = invokeError "Malformed Triad"
>       where
>         aI                               = head os
>         bI                               = os!!1
>         cI                               = os!!2
>         dI                               = os!!3
>         eI                               = os!!4

"mode2Templ8" =========================================================================================================

> mode2Templ8            :: Mode → [AbsPitch]
> mode2Templ8 mode                         = templ8
>   where
>     fName                                = "mode2templ8"
>
>     base                                 = [0,2,4,5,7,9,11]
>     templ8
>       | Ionian                   == mode = shiftMode 0 base
>       | Dorian                   == mode = shiftMode 1 base
>       | Phrygian                 == mode = shiftMode 2 base
>       | Mixolydian               == mode = shiftMode 3 base
>       | Lydian                   == mode = shiftMode 4 base
>       | Aeolian                  == mode = shiftMode 5 base
>       | Locrian                  == mode = shiftMode 6 base
>
>       | Major                    == mode = shiftMode 0 base
>       | Minor                    == mode = [0,2,3,5,7,9,11]
>
>       | chromatic                == mode = [0,1,2,3,4,5,6,7,8,9,10,11]
>       | diminished               == mode = [0,2,3,5,6,8,9,11]
>       | augmented                == mode = [0,2,4,6,8,10]
>       | otherwise                        = invokeError $ T.unwords [fName, T.show mode, "not supported yet"]
>
> shiftMode              :: Integral a ⇒ Int → [a] → [a]
> shiftMode k t                            =
>   let
>     n                                    = length t
>     t'                                   = t ++ t
>     v                                    = 12 - t' !! k
>   in
>     take n $ map (\x → (v + x) `mod` 12) (drop k t')
>
> chromatic, diminished, augmented
>                        :: Mode         
> chromatic                                = CustomMode "Chrome"
> diminished                               = CustomMode "Dim"
> augmented                                = CustomMode "Aug"
>
> findInMode               :: Pitch → PitchClass → Mode → Maybe Int
> findInMode p pc mode                     = elemIndex (abs (q2 - q1)) (mode2Templ8 mode)
>   where
>     q1                                   = fromEnum (fst p)
>     q2                                   = fromEnum pc

"ascendFrom/descendFrom" ==============================================================================================

> squeezeAPSequence      :: Directives → [AbsPitch] → Dur → Music Pitch
> squeezeAPSequence dives gliss durS
>   | dives.skipGlissandi                   = rest durS
>   | length gliss < 6                      = invokeError $ T.unwords [fName, "not enough notes"]
>   | durS < 1 / 8                          = invokeError $ T.unwords [fName, "not enough duration"]
>   | otherwise                             = chord [rest durS, dim 1 $ slur 2 $ line notes]
>   where
>     fName                                = "squeezeAPSequence"
>
>     reach              :: Rational       = fromIntegral $ length gliss
>     notes              :: [Music Pitch]  = [note (durS * 9 / (reach * 10)) (pitch x) | x ← gliss]
>
> extendModeToInfinity   :: Bool → AbsPitch → [AbsPitch] → [(AbsPitch, Int)]
> extendModeToInfinity desc start templ8   = iterate' doNext (start, 0)
>   where
>     doNext             :: (AbsPitch, Int) → (AbsPitch, Int)
>     doNext (ap, ix)                      =
>       let  
>         (ix', offs)
>           | desc                         = if ix == 0 then (nT - 1, -12) else (ix - 1, 0)
>           | ix + 1 == nT                 = (0, 12)
>           | otherwise                    = (ix + 1, 0)
>  
>         nT                               = length templ8
>         delta                            = templ8 !! ix' - templ8 !! ix  + offs
>       in
>         (ap + delta, ix')
>
> descendFrom            :: Directives → BandPart → Pitch → PitchClass → Mode → Dur → Music Pitch
> descendFrom dives bp p pc mode           = squeezeAPSequence dives (takeWhile (>= bottom) limited)
>   where
>     top                                  = absPitch p
>     bottom                               = (absPitch . fst) (relativeRange bp)
>     shift                                = deJust "first note (top) not in Mode" (findInMode p pc mode)
>     extended                             = extendModeToInfinity True top $ shiftMode shift $ mode2Templ8 mode
>     limited                              = take 28 (map fst extended)
>
> ascendFrom             :: Directives → BandPart → Pitch → PitchClass → Mode → Dur → Music Pitch
> ascendFrom dives bp p pc mode            = squeezeAPSequence dives (takeWhile (<= top) limited)
>   where
>     top                                  = (absPitch . snd) (relativeRange bp)
>     bottom                               = absPitch p
>     shift                                = deJust "first note (bottom) not in Mode" (findInMode p pc mode)
>     extended                             = extendModeToInfinity False bottom $ shiftMode shift $ mode2Templ8 mode
>     limited                              = take 28 (map fst extended)

ranges ================================================================================================================

> instrumentLimit :: Double
> instrumentLimit = fromIntegral $ fromEnum Gunshot

re instrumentRange content, see:
   https://www.orchestralibrary.com/reftables/rang.html
also
   https://philharmonia.co.uk/resources/instruments/
   https://omeka-s.grinnell.edu/s/MusicalInstruments

> instrumentAbsPitchRange inst             = instrumentPitchRange inst >>= Just . BF.bimap absPitch absPitch
>
> instrumentPitchRange   :: InstrumentName → Maybe (Pitch, Pitch)
> instrumentPitchRange inst                =
>    case inst of
>       Piccolo                   → Just (( D, 5), ( C, 8)) -- C piccolo
>       Flute                     → Just (( C, 4), ( D, 7))
>       -- AltoFlute
>       Oboe                      → Just ((Bf, 3), ( A, 6))
>       -- Oboe d'amore
>       EnglishHorn               → Just (( E, 2), ( C, 6))
>       -- BassOboe
>       Clarinet                  → Just (( D, 3), ( B, 6)) -- Bb clarinet
>       -- BassetHorn
>       -- BassClarinet
>       Bassoon                   → Just ((Bf, 1), (Ef, 5))
>       -- ContraBassoon
>       SopranoSax                → Just ((Af, 3), ( F, 6)) -- Bb soprano
>       AltoSax                   → Just (( D, 3), ( B, 6)) -- Eb alto
>       TenorSax                  → Just ((Af, 2), ( F, 5)) -- Bb tenor
>       BaritoneSax               → Just (( D, 2), ( B, 5)) -- Eb baritone
>       -- BassSax
>
>       FrenchHorn                → Just (( B, 1), ( F, 5)) -- F horn
>       -- WagnerTuben
>       Trumpet                   → Just (( E, 3), ( C, 6)) -- Bb trumpet
>       -- PiccoloTrumpet
>       -- ExoticTrumpet
>       -- AltoTrombone
>       Trombone                  → Just (( E, 2), ( F, 5))
>       -- BassTrombone
>       -- ContraBassTrombone
>       Tuba                      → Just (( D, 1), ( F, 4))
>       -- Euphonium
>
>       Timpani                   → Just (( D, 2), ( C, 4))
>       Xylophone                 → Just (( F, 4), ( C, 8))
>       Marimba                   → Just (( C, 2), ( C, 7))
>       Glockenspiel              → Just (( G, 5), ( C, 8))
>       Vibraphone                → Just (( F, 3), ( F, 6))
>       MusicBox                  → Just (( C, 4), ( E, 7)) -- made up out of thin air
>       Lead3Calliope             → Just (( C, 3), ( G, 5))
>       Percussion                → Nothing
>       -- Chimes
>       AcousticGuitarNylon       → Just (( E, 2), ( B, 6))
>       AcousticGuitarSteel       → Just (( E, 2), ( B, 6))
>       ElectricGuitarJazz        → Just (( E, 2), ( B, 6))
>       ElectricGuitarClean       → Just (( E, 2), ( B, 6))
>       ElectricGuitarMuted       → Just (( E, 2), ( B, 6))
>       OverdrivenGuitar          → Just (( E, 2), ( B, 6))
>       DistortionGuitar          → Just (( E, 2), ( B, 6))
>       OrchestralHarp            → Just (( C, 1), (Fs, 7))
>       AcousticBass              → Just (( E, 1), ( C, 8))
>       ElectricBassFingered      → Just (( E, 1), ( C, 8))
>       ElectricBassPicked        → Just (( E, 1), ( C, 8))
>       Sitar                     → Just (( C, 2), ( E, 5))
>       FretlessBass              → Just (( E, 1), ( G, 4))
>       SlapBass1                 → Just (( E, 1), ( C, 8))
>       SlapBass2                 → Just (( E, 1), ( C, 8))
>       SynthBass1                → Just (( E, 1), ( C, 8))
>       SynthBass2                → Just (( E, 1), ( C, 8))
>
>       AcousticGrandPiano        → Just (( A, 0), ( C, 8))
>       BrightAcousticPiano       → Just (( A, 0), ( C, 8))
>       ElectricGrandPiano        → Just (( A, 0), ( C, 8))
>       HonkyTonkPiano            → Just (( A, 0), ( C, 8))
>       RhodesPiano               → Just (( A, 0), ( C, 8))
>       ChorusedPiano             → Just (( A, 0), ( C, 8))
>       Celesta                   → Just (( C, 4), ( C, 8))
>       Harpsichord               → Just (( F, 1), ( F, 6))
>       -- Harmonium
>       ChurchOrgan               → Just (( C, 2), ( C, 7))
>       ReedOrgan                 → Just (( C, 2), ( C, 7))
>       HammondOrgan              → Just (( C, 2), ( C, 7))
>
>       Violin                    → Just (( G, 3), ( A, 7))
>       Viola                     → Just (( C, 3), ( E, 6))
>       Cello                     → Just (( C, 2), ( C, 6))
>       Contrabass                → Just (( C, 1), (Cs, 2))
>       StringEnsemble1           → Just
>                                    $ unionRanges
>                                    $ map (fromJust . instrumentPitchRange)
>                                          (Violin:Viola:[Cello])
>
>       Banjo                     → Just (( C, 3), ( E, 5))
>       Harmonica                 → Just (( G, 3), ( F, 7))
>
>       ChoirAahs                 → Just (( C, 3), ( C, 6))
>
>       _                         → Nothing
>
> nonPitchedInstrument   :: InstrumentName → Bool
> nonPitchedInstrument kind                =
>   case kind of
>     Agogo                                → True
>     Applause                             → True
>     BirdTweet                            → True
>     BreathNoise                          → True
>     Gunshot                              → True
>     Helicopter                           → True
>     Percussion                           → True
>     ReverseCymbal                        → True
>     Seashore                             → True
>     SynthDrum                            → True
>     TaikoDrum                            → True
>     TelephoneRing                        → True
>     Timpani                              → True
>     Woodblock                            → True
>     _                                    → False
>
> findBetterInstrument   :: InstrumentName → (AbsPitch, AbsPitch) → InstrumentName
> findBetterInstrument than (playedLo, playedHi)
>                                          =
>   if null rangedInsts
>     then than
>     else snd $ minimumBy (comparing fst) rangedInsts
>   where
>     rangedInsts        :: [(Int, InstrumentName)]
>     rangedInsts                          = mapMaybe judgeScore (fst allKinds)
>
>     judgeScore         :: InstrumentName → Maybe (Int, InstrumentName)
>     judgeScore cand                      = (\j → if nonPitchedInstrument j then Nothing else Just j) cand
>                                            >>= instrumentAbsPitchRange >>= uncurry (fitsIn cand)
>     
>     fitsIn             :: InstrumentName → AbsPitch → AbsPitch → Maybe (Int, InstrumentName)
>     fitsIn cand rangeLo rangeHi          =
>       let
>         rng                              = (rangeLo, rangeHi)
>       in
>         if inRange rng playedLo && inRange rng playedHi 
>           then Just (snd rng - fst rng, cand)
>           else Nothing
>
> selectRanged           :: [InstrumentName] → Array Int (InstrumentName, (AbsPitch, AbsPitch))
> selectRanged is                          = listArray (1, nqual) qual
>   where
>     fName                                = "selectRanged"
>
>     qual                                 = mapMaybe (\i → instrumentAbsPitchRange i >>= Just . (i,)) is
>     nqual                                = if null qual
>                                              then invokeError $ T.unwords [fName, "empty"]
>                                              else length qual
>
>   -- calibrate (0,1) to a desired range e.g. (24,92)
> denorm                 :: Double → (Double, Double) → Double
> denorm r (lo, up)                        = lo + r * (up-lo)
>
> denormVector           :: Double → Array Int b → b
> denormVector norm vect                   = profess
>                                              (norm >= 0 && norm <= 1)
>                                              (T.unwords ["denormVector:", "bad input norm"])
>                                              (vect ! (lo + floor (denorm norm frange)))
>   where
>     (lo, hi)                             = bounds vect
>     frange                               = (0, fromIntegral (hi - lo + 1) - 0.000_001)
>
> randomNorms            :: StdGen → [Double]
> randomNorms genR                         = x : randomNorms genR'
>    where
>      (x, genR')                          = randomR (0,1) genR
>
> randomNormSets         :: Int → StdGen → [[Double]]
> randomNormSets n genR                    = takeWhile (not . null) $ unfoldr (Just . splitAt n) (randomNorms genR)

instrument range checking =============================================================================================

> unionRanges            :: (Ord a, Ord b) ⇒ [(a, b)] → (a, b)
> unionRanges []                           = invokeError "empty union range list"
> unionRanges rs                           = ( minimum (map fst rs)
>                                            , maximum (map snd rs) )
> intersectRanges        :: (Ord b, Show b) ⇒ [(b, b)] → Maybe (b, b)
> intersectRanges (r:rs)                   =
>   case uncurry compare inverted of
>     LT                                   → Just inverted
>     EQ                                   → Just inverted
>     GT                                   → Nothing
>   where
>     inverted                             = ( maximum (map fst (r:rs))
>                                            , minimum (map snd (r:rs)) )
> intersectRanges _                        = invokeError "empty intersect range list"
>
> data BandPart =
>   BandPart {
>     bpInstrument       :: InstrumentName
>   , bpTranspose        :: AbsPitch
>   , bpHomeVelocity     :: StdLoudness}
>   deriving Show
> defBandPart                              = BandPart ElectricGrandPiano 0 NF
> bandPartContext        :: BandPart → MContext
> bandPartContext bp = MContext {mcTime = 0, mcInst = bp.bpInstrument, mcDur = metro2, mcVol=stdVelocity bp.bpHomeVelocity}
> relativeRange          :: BandPart → (Pitch, Pitch)
> relativeRange bp                         =
>   let
>     recenter           :: AbsPitch → Pitch
>     recenter                             = trans (-bp.bpTranspose) . pitch
>   in
>     fromJust (instrumentAbsPitchRange bp.bpInstrument) & both %~ recenter
>
> makePitched            :: InstrumentName → AbsPitch → AbsPitch → StdLoudness → BandPart
> makePitched iname apGlobal apLocal       = BandPart iname (apGlobal + apLocal)
>
> makeNonPitched         :: StdLoudness → BandPart
> makeNonPitched                           = BandPart Percussion 0
>
> bandPart               :: BandPart → Music Pitch → Music1
> bandPart bp                              = mMap bChanger . instrument bp.bpInstrument . transpose bp.bpTranspose
>                                              where bChanger p = (p, [Volume (stdVelocity bp.bpHomeVelocity)])
>
> orchestraPart          :: BandPart → Music1 → Music1
> orchestraPart bp                         = mMap oChanger . instrument bp.bpInstrument . transpose bp.bpTranspose
>   where
>     oChanger (p, nas)                    =
>       let
>         nad                              = slurpNas nas
>       in
>         (p, if isJust (nad ^. nadName)
>               then nas
>               else nas ++ ([Volume (stdVelocity bp.bpHomeVelocity) | isNothing (nad ^. nadVolume)]))
>
> bendNote               :: BandPart → PitchClass → Octave → Dur → AbsPitch → Music1
> bendNote bp pc o durB _                  =
>   note durB ((pc, o), [Volume (stdVelocity bp.bpHomeVelocity)])
>
> slurpNas               :: [NoteAttribute] → NoteAttributeDigest
> slurpNas                                 = foldl' slurpOne defNoteAttributeDigest
>   where
>     slurpOne nad (Dynamics s)            = nad & (nadName   ?~ T.pack s)
>     slurpOne nad (Params ps)             = nad & (nadParams ?~ VB.fromList ps)
>     slurpOne nad (Volume v)              = nad & (nadVolume ?~ v)
>     slurpOne nad (Fingering _)           = nad

examine song for instrument and percussion usage ======================================================================

> class Glue a where
>   ainst                :: a → GMKind
>   apitch               :: a → AbsPitch
>   atime                :: a → Double
> instance Glue MEvent where
>   ainst mev                              =
>     case mev.eInst of
>       Percussion                         → Right $ forcePitchToNPI mev.ePitch
>       _                                  → Left mev.eInst
>   apitch mev                             = mev.ePitch
>   atime mev                              = fromRational mev.eTime
>
> instance Glue NoteMsg where
>   ainst nm                               =
>     if nm ^. smInstId < 0
>       then Right $ forcePitchToNPI (nm ^. smPitch)
>       else Left $ toEnum $ nm ^. smInstId
>   apitch nm                              = nm ^. smPitch
>   atime nm                               = fromRational (nm ^. smTime)
>
> initShred              :: ∀ e . Glue e ⇒ e → Shred
> initShred glue                           =
>    Shred
>      (apitch glue, atime glue)
>      (apitch glue, atime glue)
>      1
>
> combineShreds          :: Shred → Shred → Shred
> combineShreds s1 s2                      =
>   s1 & (shLowNote .~
>           (if (s1 ^. shLowNote) < (s2 ^. shLowNote)
>             then s1 ^. shLowNote
>             else s2 ^. shLowNote))
>      . (shHighNote .~
>           (if (s1 ^. shHighNote) > (s2 ^. shHighNote)
>             then s1 ^. shHighNote
>             else s2 ^. shHighNote))
>      . (shCount +~ s2 ^. shCount)
>
> captureSong           :: Song → IO Song
> captureSong (Song name music _ nms)      = do
>   let ding                               = if null nms then shredMusic music else shredMidi nms
>   return $ Song name music ding nms
>   where
>     shredMusic m                         =
>       let
>         mevs                             = fst $ musicToMEvents defaultContext (toMusic1 m)
>       in
>         foldl' updShredding Map.empty mevs
>     shredMidi nms                        = foldl' updShredding Map.empty (concat nms)
>
> updShredding          :: ∀ e . Glue e ⇒ Map GMKind Shred → e → Map GMKind Shred
> updShredding ding glue                   =
>    Map.insertWith combineShreds (ainst glue) (initShred glue) ding
>
> critiqueShred          :: (GMKind, Shred) → [(InstrumentName, [Text])]
> critiqueShred (kind, shred)              = critiqueNote (shred ^. shLowNote) ++ critiqueNote (shred ^. shHighNote)
>   where
>     critiqueNote (p, _)                  =
>       if inRange rng p
>           then []
>           else singleton (instr, singleton $ T.unwords ["...", T.show p, "out of range", T.show rng])
>
>     (instr, rng)                         =
>       case kind of
>         Left iname                       → (iname, fromMaybe (0, qMidiInt128 - 1) (instrumentAbsPitchRange iname))
>         _                                → (Percussion, (0, qMidiInt128 - 1)) 

perc helpers ==========================================================================================================

> percm                  :: PercussionSound → [Dur] → Music Pitch
> percm psound durs                        = line (map (perc psound) durs)
>
> percBDqn, percOHHqn, percCHHqn, percCCqn, percRCqn, percSDqn, percLTqn, percHTqn
>                        :: Music Pitch
> percBDqn =  perc BassDrum1     qn
> percOHHqn = perc OpenHiHat     qn
> percCHHqn = perc ClosedHiHat   qn
> percCCqn  = perc CrashCymbal1  qn
> percRCqn  = perc RideCymbal1   qn
> percSDqn  = perc AcousticSnare qn
> percLTqn =  perc LowTom        qn
> percHTqn =  perc HighTom       qn
>
> percBDen, percOHHen, percCHHen, percCCen, percRCen, percSDen, percLTen, percHTen
>                        :: Music Pitch
> percBDen =  perc BassDrum1     en
> percOHHen = perc OpenHiHat     en
> percCHHen = perc ClosedHiHat   en
> percCCen  = perc CrashCymbal1  en
> percRCen  = perc RideCymbal1   en
> percSDen  = perc AcousticSnare en
> percLTen =  perc LowTom        en
> percHTen =  perc HighTom       en
>
> percBDsn, percOHHsn, percCHHsn, percCCsn, percRCsn, percSDsn, percLTsn, percHTsn
>                        :: Music Pitch
> percBDsn =  perc BassDrum1     sn
> percOHHsn = perc OpenHiHat     sn
> percCHHsn = perc ClosedHiHat   sn
> percCCsn  = perc CrashCymbal1  sn
> percRCsn  = perc RideCymbal1   sn
> percSDsn  = perc AcousticSnare sn
> percLTsn =  perc LowTom        sn
> percHTsn =  perc HighTom       sn

play water ============================================================================================================

> oceans, seas, water    :: Music Pitch    
> oceans                                   = line $ map nRandom2Note $ randomNorms $ mkStdGen 259
> seas                                     = line $ map nRandom2Perc $ randomNorms $ mkStdGen 747
> water                                    = (rest en :+: oceans) :=: seas
>
> nRandom2Note           :: Double → Music Pitch
> nRandom2Note r                           = note qn $ pitch $ round $ denorm r (24, 92)
>
> nRandom2Perc           :: Double → Music Pitch
> nRandom2Perc r                           = perc (toEnum $ round $ denorm r (0, 46)) qn

music-related utilities ===============================================================================================
          some code _copied_ from HSoM and Euterpea - if you feel strongly, I'll do it the right way with exports

> defaultContext         :: MContext
> defaultContext                           =
>   MContext
>     {  mcTime = 0
>      , mcInst = AcousticGrandPiano
>      , mcDur = metro 120 qn
>      , mcVol = 100}
>
> trill                  :: Int → Dur → Music Pitch → Music Pitch
> trill i sDur (Prim (Note tDur p))        =
>    if sDur >= tDur  then note tDur p
>                     else  note sDur p :+: 
>                           trill  (negate i) sDur 
>                                  (note (tDur-sDur) (trans i p))
> trill i dDur (Modify (Tempo r) m)        = tempo r (trill i (dDur*r) m)
> trill i dDur (Modify cont m)             = Modify cont (trill i dDur m)
> trill _ _ _                              = 
>       invokeError "trill: input must be a single note."
>
> trill'                 :: Int → Dur → Music Pitch → Music Pitch
> trill' i sDur m                          = trill (negate i) sDur (transpose i m)
>
> trilln                 :: Int → Int → Music Pitch → Music Pitch
> trilln i nTimes m                        = trill i (dur m / fromIntegral nTimes) m
>
> trilln'                :: Int → Int → Music Pitch → Music Pitch
> trilln' i nTimes m                       = trilln (negate i) nTimes (transpose i m)
>
> roll                   :: Dur → Music Pitch → Music Pitch
> rolln                  :: Int → Music Pitch → Music Pitch
>
> roll                                     = trill  0
> rolln                                    = trilln 0
>
> percPitchRange         :: (Int, Int)
> percPitchRange                           = (fromEnum AcousticBassDrum + 35
>                                           , fromEnum OpenTriangle + 35)
> npiPitchRange          :: (Int, Int)
> npiPitchRange                            = (21, 108)
> npiPitchRangeW         :: (Word, Word)
> npiPitchRangeW                           = npiPitchRange & both %~ fromIntegral
>
> forcePitchToPerc       :: AbsPitch → PercussionSound
> forcePitchToPerc ap                      = deJust (T.unwords ["no PercussionSound at", T.show ap]) (pitchToPerc ap)
>
> forcePitchToNPI        :: AbsPitch → NPInstrumentName
> forcePitchToNPI ap                       = deJust (T.unwords ["no NPInstrumentName at", T.show ap]) (pitchToNPI ap)
>
> pitchToPerc            :: AbsPitch → Maybe PercussionSound
> pitchToPerc ap                           =
>   if ap == clip percPitchRange ap
>     then Just $ toEnum (ap - 35)
>     else Nothing
>
> pitchToNPI             :: AbsPitch → Maybe NPInstrumentName
> pitchToNPI ap                            = if ap == clip npiPitchRange ap
>                                              then Just ap
>                                              else Nothing

Conversion functions between midi file path and Song ==================================================================
 
> convertFromMidi        :: Text → IO Song
> convertFromMidi path                     = do
>   midi_                                  ← M.importFile $ T.unpack path
>   let midi                               = case midi_ of
>                                              Left err → invokeError $ T.pack err
>                                              Right m  → m
>   let music                              = rest 0
>   nms                                    ← extractNoteMsgs midi
>   return $ Song (removeExtension path) music Map.empty nms
> 
> convertToMidi          :: Text → Song → IO ()
> convertToMidi path song                  = do
>   writeMidi2 (T.unpack path) (song ^. songMusic)
>
> checkMidiSong          :: Song → Maybe Song
> checkMidiSong song                       =
>   let
>     allGood                              = all okTrack (song ^. songNoteMsgs)
>     okTrack                              = all okNote
>     okNote (NoteMsg _ p _ i _)           = i >= 0 || clip npiPitchRange p == p
>   in
>     if allGood then Just song else Nothing

songlet We Hate Him ===================================================================================================

> songletTempo           :: Dur
> songletTempo                             = 1
> songletTranspose       :: AbsPitch
> songletTranspose                         = 0
>
> songletLead            :: BandPart
> songletLead                              = makePitched HammondOrgan     songletTranspose        0        NF
>
> songlet                :: Music (Pitch, [NoteAttribute])
> songlet                                  =
>    removeZeros
>    $ tempo songletTempo
>    $ keysig G Dorian
>    $ bandPart songletLead mel
>
>    where
>
>    mel                 :: Music Pitch
>    --                      We
>    mel = line  [rest dqn, g 4 en
>    --             Hate     Him     We      Hate      Him     We  
>                  ,  bf 4 en, g 4 qn, g 4 en, bf 4 en,  g 4 qn, g 4 en
>    --             real-     ly      real-    ly      Hate     Him     We
>                  ,   a 4 en, f 4 en, a 4 en,  c 5 en, bf 4 en, g 4 qn]

songlet Whelp Narp ===================================================================================================

> wxTempo                :: Dur
> wxTempo                                  = 2
> wxTranspose            :: AbsPitch
> wxTranspose                              = 4
>
> wxLead, wxStrings, wxBass, wxPerc
>                        :: BandPart
> wxLead                                   = makePitched    AltoSax              wxTranspose 0 SF
> wxStrings                                = makePitched    AcousticGuitarNylon  wxTranspose 0 SF
> wxBass                                   = makePitched    ElectricBassPicked   wxTranspose 0 NF
> wxPerc                                   = makeNonPitched                                    NF
>
> whelplet              :: Music (Pitch, [NoteAttribute])
> whelplet                                =
>    removeZeros
>    $ tempo wxTempo
>    $ keysig C Mixolydian
>    $     {- bandPart wxLead                    (wxAltoI :+: wxAltoII)
>      :=: bandPart wxStrings                (wxTenorI :+: wxTenorII)
>      :=: bandPart wxBass                (wxBaritoneI :+: wxBaritoneII)
>      :=: -} bandPart wxPerc                    wxP1
>   where

Percussion-----

>   p1 = perc LowTom
>   p2 = perc AcousticSnare
>   p3 = perc CrashCymbal2
>   r1 = tempo (3/2) $ line [p1 qn, p1 qn, p1 qn, p2 hn, p1 qn]
>
>   wxP1 = (r1 :+: p1 hn :+: rest dwn)
>      :+: (r1 :+: p1 hn :+: rest dwn)
>      :+: (r1 :+: p1 hn :+: rest dwn)
>      :+: (r1 :+: rest qn :+: roll sn (p2 qn) :+: p3 wn)

The End