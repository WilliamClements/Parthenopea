> {-# LANGUAGE Arrows #-}
> {-# LANGUAGE LambdaCase #-}
> {-# LANGUAGE NumericUnderscores #-}
> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE TypeFamilies #-} 
> {-# LANGUAGE UnicodeSyntax #-}

Modulation
William Clements
November 6, 2023

> module PLib.Repro.Modulation where
>
> import Control.Arrow.Operations
> import Data.Array.Unboxed
> import qualified Data.Bifunctor          as BF
> import Data.Bits
> import Data.Complex
> import Data.Foldable
> import Data.Graph (Graph)
> import qualified Data.Graph              as Graph
> import Data.List ( iterate' )
> import Data.Map.Strict ( Map )
> import qualified Data.Map.Strict         as Map
> import Data.Maybe
> import Data.MemoTrie
> import Data.Text ( Text )
> import qualified Data.Text               as T
> import qualified Data.Vector.Unboxed     as VU
> import Data.Word ( Word64 )
> import Euterpea.IO.Audio.Basics ( outA )
> import Euterpea.IO.Audio.BasicSigFuns
> import Euterpea.IO.Audio.Types
> import GHC.Generics ( Generic ) 
> import PLib.Debug
> import PLib.Music.Siren
> import PLib.Repro.EnvelopesWork
> import PLib.SoundFont.Utility

"A modulator is defined by its sfModSrcOper, its sfModDestOper, and its sfModSrcAmtOper"
--SoundFont spec

struct sfInstModList
{
  SFModulator sfModSrcOper;
  SFGenerator sfModDestOper;
  SHORT modAmount;
  SFModulator sfModAmtSrcOper;
  SFTransform sfModTransOper;
};

> data Modulator                           =
>   Modulator {
>     mrModId            :: Node
>   , mrModSrc           :: ModSrc
>   , mrModDest          :: ModDestType
>   , mrModAmount        :: Double
>   , mrAmountSrc        :: ModSrc}
>   deriving (Eq, Show)  
> defModulator           :: Modulator
> defModulator                             =
>   Modulator
>    0 
>    defModSrc 
>    NoDestination 
>    0
>    defModSrc
>
> data ModKey                              =
>   ModKey {
>     krSrc              :: ModSrc
>   , krDest             :: ModDestType
>   , krAmtSrc           :: ModSrc}
>   deriving (Eq, Ord)
> modKey                 :: Modulator → ModKey
> modKey m8r                               =
>   ModKey m8r.mrModSrc m8r.mrModDest m8r.mrAmountSrc
>
> data ModDestType                         =
>     NoDestination
>   | ToPitch
>   | ToFilterFc
>   | ToVolume
>   | ToInitAtten
>   | ToChorus
>   | ToReverb
>   | ToLink Node
>   deriving (Eq, Ord, Show)
>
> data ModSrcSource                        =
>     FromNoController
>   | FromNoteOnVel
>   | FromNoteOnKey
>   | FromLinked
>   deriving (Eq, Ord, Show)
>
> data ModSrc                              =
>   ModSrc {
>     msMapping          :: Mapping
>   , msSource           :: ModSrcSource}
>   deriving (Eq, Ord, Show)
>
> defModSrc              :: ModSrc
> defModSrc                                = ModSrc defMapping FromNoController
>
> data Mapping =
>   Mapping {
>     msContinuity     :: Continuity
>   , msBiPolar        :: Bool  
>   , msMax2Min        :: Bool}
>   deriving (Eq, Ord, Show)
>
> data Continuity =
>     Linear
>   | Concave
>   | Convex
>   | Switch
>   deriving (Eq, Ord, Show, Enum)
>
> defMapping             :: Mapping
> defMapping                               = Mapping Linear False False 
> allMappings            :: [Mapping]
> allMappings                              = [Mapping cont bipolar max2min 
>                                                   | cont                  ← [Linear, Concave, Convex, Switch]
>                                                        , bipolar          ← [False, True]
>                                                              , max2min    ← [False, True]]                                          

Modulator management is complex considering small impact ==============================================================

Nonetheless, trying hard here for 100 percent correctness and support, even with high numbers of mods.

Function renumberMods called by resolveMods forces Modulator identifiers into a canonical sequence, as required by
Modulator's Eq instance.

> resolveMods            :: Modulation → [Modulator] → [Modulator] → Modulation
> resolveMods m8n m8rs dm8rs               = m8n{mModsMap = compileMods checked}
>   where
>     sifted, checked    :: [Modulator]
>     sifted                               = renumberMods $ siftMods $ Map.elems uniqued 
>     checked                              = profess
>                                              (freeOfCycles sifted)
>                                              "cycles in modulator graph"
>                                              sifted    

Only one Modulator may occupy a spot for its ModKey per the opening slogan.

>     uniqued            :: Map ModKey Modulator
>     uniqued                              = foldl' occupy Map.empty (dm8rs ++ m8rs)
>                                              where occupy m m8r = Map.insert (modKey m8r) m8r m
>
> freeOfCycles           :: [Modulator] → Bool
> freeOfCycles m8rs                        = null $ cyclicNodes $ makeGraph edgeList
>   where
>     nodeList           :: Map ModDestType [Modulator]
>     nodeList                             = Map.filterWithKey winnow (compileMods m8rs)
>                                              where winnow k _ = (isJust . outGoing) k
>     edgeList           :: [(Node, [Node])]
>     edgeList                             = map (BF.bimap nodeFrom (map mrModId)) (Map.toList nodeList)
>     nodeFrom           :: ModDestType → Node
>     nodeFrom mdt                         =
>       maybe
>         (error $ unwords ["only ToLink forms a ModDestType to be turned into a Node"])
>         fromIntegral
>         (outGoing mdt)
>
> -- | Calculates all the nodes that are part of cycles in a graph.
> cyclicNodes            :: Graph → [Node]
> cyclicNodes graph                        = (map fst . filter isCyclicAssoc . assocs) graph
>   where
>     isCyclicAssoc                        = uncurry (reachableFromAny graph)
>
> -- | In the specified graph, can the specified node be reached, starting out
> -- from any of the specified vertices?
> reachableFromAny       :: Graph → Node → [Node] → Bool
> reachableFromAny graph node              = elem node . concatMap (Graph.reachable graph)
>
> outGoing               :: ModDestType → Maybe Node
> outGoing                                 =
>   \case
>     ToLink mId                           → Just mId
>     _                                    → Nothing
>
> data Sifting                             =
>   Sifting {
>       ssCounter        :: Int
>     , ssCurrent        :: [Modulator]
>     , ssPrevious       :: [Modulator]}
>     deriving Show 
>
> eliminateDanglingMods  :: Sifting → Sifting
> eliminateDanglingMods ting               =
>   Sifting 
>     (ting.ssCounter + 1) 
>     newTry 
>     ting.ssCurrent
>   where
>     -- examine result of the previous generation
>     -- use it to produce next generation, dropping nodes that:
>     -- 1. expect linked sources but have none
>     -- 2. consist of an outbound link (by Id) to non-existent mod
>     --     or
>     -- 3. are superseded
>     newTry             :: [Modulator] 
>     newTry                               =
>       profess
>         (ting.ssCounter <= 10)
>         "maximum of 10 tries exceeded..."
>         (filter shouldStay ting.ssCurrent)
>
>     shouldStay m8r                       = linkageInOk && linkageOutOk
>       where
>         linkageInOk                      =
>           FromLinked /= m8rSource || maybe False (not . null) (Map.lookup (ToLink m8r.mrModId) byModDestType)
>         linkageOutOk                     =
>           let
>             matched node                 = isJust $ find ((== node) . mrModId) ting.ssCurrent
>           in
>             maybe True matched (outGoing m8r.mrModDest)
>         m8rSource                        = msSource m8r.mrModSrc
>         byModDestType                    = compileMods ting.ssCurrent
>
> siftMods               :: [Modulator] → [Modulator]
> siftMods m8rs                            = (head $ dropWhile unfinished generations).ssCurrent
>   where
>     generations        :: [Sifting]      = iterate' eliminateDanglingMods (Sifting 0 m8rs [])
>     unfinished Sifting{ssCurrent, ssPrevious}
>                                          = ssCurrent /= ssPrevious
>
> compileMods            :: [Modulator] → Map ModDestType [Modulator]
> compileMods                              = foldl' mfolder Map.empty
>   where
>     mfolder m m8r                        = Map.insertWith (++) m8r.mrModDest [m8r] m
>
> renumberMods           :: [Modulator] → [Modulator]
> renumberMods m8rs                        = map renumber m8rs
>   where
>     subs               :: [(Node, Node)]
>     subs                                 = zipWith (\i m → (mrModId m, i)) [0..] m8rs
>     renumber           :: Modulator → Modulator
>     renumber m8r@Modulator{mrModId, mrModDest}
>                                          =
>       let
>         upd mid                          = deJust "upd mid" $ lookup mid subs
>       in
>         m8r{  mrModId                    = upd mrModId
>             , mrModDest                  = (\case (ToLink m)         → ToLink $ upd m;
>                                                   o                  → o) mrModDest}
>
> unpackModSrc           :: Word → Maybe ModSrc
> unpackModSrc wIn                         =
>   mmapping
>     >>= addMapping 
>     >>= addSource
>   where
>     mmapping                             = Just defMapping
>                                              >>= addContinuity
>                                              >>= addBiPolar
>                                              >>= addMax2Min
>
>     cont, bipolar, max2Min, src
>                        :: Int
>     cont                                 = fromIntegral   (wIn `shift` (-10))    `mod` 64
>     bipolar                              = fromIntegral   (wIn `shift` (-9))     `mod` 2
>     max2Min                              = fromIntegral   (wIn `shift` (-8))     `mod` 2
>     src                                  = fromIntegral   wIn                    `mod` 128
>
>     addContinuity from                   = if cont < 16    then Just from{msContinuity = toEnum cont}
>                                                            else Nothing
>     addBiPolar from                      = if bipolar /= 0 then Just from{msBiPolar = True}
>                                                            else Just from{msBiPolar = False}
>     addMax2Min from                      = if max2Min /= 0 then Just from{msMax2Min = True}
>                                                            else Just from{msMax2Min = False}
>     addMapping m                         = Just defModSrc{msMapping = m}
>     addSource from                       = result
>       where
>         result = case src of
>                    0      → Just from{msSource = FromNoController}
>                    2      → Just from{msSource = FromNoteOnVel}
>                    3      → Just from{msSource = FromNoteOnKey}
>                    127    → Just from{msSource = FromLinked}
>                    _      → Nothing
>
> addAmtSrc              :: ModSrc → Modulator → Maybe Modulator
> addAmtSrc amtSrc from                    =
>   (\case
>     FromLinked                           → Nothing
>     _                                    → Just from{mrAmountSrc = amtSrc}) amtSrc.msSource
>
> addSrc                 :: ModSrc → Modulator → Maybe Modulator
> addSrc modSrc from                       = Just from{mrModSrc = modSrc}
>
> addDest                :: Word → Modulator → Maybe Modulator
> addDest wIn from
>   | (wIn .&. 0x8000) /= 0                = Just from{mrModDest = ToLink $ fromIntegral wIn .&. 0x7fff}
>   | otherwise                            = case wIn of
>                                              8       → Just from{mrModDest = ToFilterFc}
>                                              15      → Just from{mrModDest = ToChorus}
>                                              16      → Just from{mrModDest = ToReverb}
>                                              48      → Just from{mrModDest = ToInitAtten}
>                                              _       → Nothing
>
> addAmount              :: Double → Modulator → Maybe Modulator
> addAmount dIn from                       = if dIn == 0
>                                              then Nothing
>                                              else Just (from{mrModAmount = dIn})
>
> defaultMods            :: [Modulator]
> defaultMods                              = [ makeDefaultMod 0 ms0 48 960     defModSrc
>                                            , makeDefaultMod 1 ms1  8 (-2400) ms2 ]
>  -- all three of these are negative unipolar, continuity varying                                                            
>   where
>     ms0                                  = ModSrc   (Mapping Concave   False  True) FromNoteOnVel
>     ms1                                  = ModSrc   (Mapping Linear    False  True) FromNoteOnVel
>  -- some implementations do not include the amount source below in the second default modulator
>     ms2                                  = ModSrc   (Mapping Switch    False  True) FromNoteOnVel
>
>     makeDefaultMod     :: Node → ModSrc → Word → Double → ModSrc → Modulator
>     makeDefaultMod mId ms igen amt aSrc  = deJust
>                                              "makeDefaultMod"
>                                              (Just defModulator{mrModId = mId}
>                                               >>= addSrc ms
>                                               >>= addDest igen
>                                               >>= addAmount amt
>                                               >>= addAmtSrc aSrc)
>
> evaluateMods           :: ModDestType → Map ModDestType [Modulator] → NoteOn → Double
> evaluateMods md graph noon               = sum $ maybe [] (map evaluateMod) (Map.lookup md graph)
>   where
>     evaluateMod m8r
>       | traceNot trace_EM False          = undefined
>       | otherwise                        = getValue m8r.mrModSrc * m8r.mrModAmount * getValue m8r.mrAmountSrc
>       where
>         fName          :: Text           = "evaluateMod"
>         trace_EM       :: Text           = T.unwords [fName, T.show m8r.mrModId, T.show md, T.show noon]
>
>         getValue modSrc                  =
>           case modSrc.msSource of
>             FromNoController             → 1
>             FromNoteOnVel                → evaluateNoteOn modSrc.msMapping noon.noteOnVel 
>             FromNoteOnKey                → evaluateNoteOn modSrc.msMapping noon.noteOnKey 
>             FromLinked                   → evaluateMods (ToLink m8r.mrModId) graph noon
>
>     evaluateNoteOn ping n                = controlDenormal ping (0, 1) (fromIntegral n / qMidiDouble128)
>
> evaluateModSignals     :: Text → Modulation → ModDestType → NoteOn → ModSignals → Double
> evaluateModSignals tag m8n md noon (ModSignals xenv xlfo xvib)
>                                          = converter md (xmodEnv + xmodLfo + xvibLfo + xmods)
>  where
>    fName                                 = "evaluateModSignals"
>
>    converter                             =
>      \case
>         ToVolume                         → fromCentibels
>         _                                → fromCents
>
>    mco                                   =
>      case md of
>        ToPitch                           → m8n.toPitchCo
>        ToFilterFc                        → m8n.toFilterFcCo
>        ToVolume                          → m8n.toVolumeCo
>        _                                 → invokeError $
>          T.unwords [fName, "only ToPitch, ToFilterFc, and ToVolume supported", tag, T.show md]
>
>    xmodEnv                               = xenv * mco.xModEnvCo
>    xmodLfo                               = xlfo * mco.xModLfoCo
>    xvibLfo                               = xvib * mco.xVibLfoCo
>    xmods                                 = evaluateMods md m8n.mModsMap noon

Filters are complex AND have a large impact ===========================================================================

> procFilter             :: ∀ p . Clock p ⇒ Lowpass → Signal p (Double, Double) Double
> procFilter lp@Lowpass{lowpassType}       =
>   case lowpassType of
>     ResonanceNone                        → error $ unwords ["should not reach procFilter if", show lowpassType]
>     ResonanceSVF                         → procSVF lp
>     ResonanceChamberlin                  → procChamberlin lp

State Variable Filter =================================================================================================

see source https://karmafx.net/docs/karmafx_digitalfilters.pdf

> procSVF                :: ∀ p . Clock p ⇒ Lowpass → Signal p (Double,Double) Double
> procSVF lp                               =
>   proc (x, fc) → do
>     let f1                               = fudge * sin (theta fc)
>     rec
>       let yL                             = f1 * yB + yL'
>       let yH                             = (x + x') / 2 - yL' - damp * yB'
>       let yB                             = f1 * yH + yB'
>
>       x' ← delay 0                       ⤙ x
>       yL' ← delay 0                      ⤙ yL
>       yB' ← delay 0                      ⤙ yB
>     outA                                 ⤙ yL
>   where
>     damp                                 = 1 / fromCentibels (lowpassQ lp)
>     theta c                              = pi * c / rate (undefined :: p)
>     fudge                                = 1.0 -- ZOX 1.8 -- ZOX

see source https://ccrma.stanford.edu/~jos/svf/svf.pdf

> procChamberlin         :: ∀ p . Clock p ⇒ Lowpass → Signal p (Double,Double) Double
> procChamberlin _                         =
>   proc (x, fc) → do
>     let wcT                              = fudge * sin (theta fc)
>     rec
>       let yL                             = tracer "yL" $ wcT * p2 + yL'
>
>       let p0                             = (x - yL') - sqrt 2
>       let p1                             = p0 * wcT + p2'
>       let p2                             = p1 * wcT + yL'
>
>       yL' ← delay 0                      ⤙ yL
>       p2' ← delay 0                      ⤙ p2
>     outA                                 ⤙ yL
>   where
>     theta c                              = pi * c / rate (undefined :: p)
>     fudge                                = 1 -- ZOX 1 / fromCentibels (lowpassQ lp)

Miscellaneous =========================================================================================================

> doLFO                  :: ∀ p . Clock p ⇒ Maybe LFO → Signal p () Double
> doLFO                                    = maybe (constA 0) makeSF
>   where
>     makeSF             :: LFO → Signal p () Double
>     makeSF o                             = 
>       proc _ → do
>         y ← triangleWave o.lfoFrequency  ⤙ ()
>         z ← delayLine    o.lfoDelay      ⤙ y
>         outA                             ⤙ z
>
> triangleWave           :: ∀ p . Clock p ⇒ Double → Signal p () Double
> triangleWave freq                        = 
>   proc _ → do
>     osc triangleWaveTable 0              ⤙ freq
>
> modVib                 :: ∀ p . Clock p ⇒ Double → Double → Signal p Double Double
> modVib rateV depth                        =
>   proc sIn → do
>     vib    ← osc sineTable 0             ⤙ rateV
>     sOut   ← delayLine1 0.2              ⤙ (sIn,0.1+depth*vib)
>     outA                                 ⤙ sOut
>
> echo                   :: ∀ p . Clock p ⇒ Signal p Double Double
> echo                                     =
>   proc sIn → do
>     rec
>       fb   ← delayLine 0.04              ⤙ sIn + 0.7*fb
>       fb'  ← delayLine 0.06              ⤙ sIn + 0.7*fb'
>       fb'' ← delayLine 0.1               ⤙ sIn + 0.7*fb''
>     outA ⤙ (fb + fb' + fb'')                           -- ZOX fb/3?
>
> sawtooth               :: ∀ p . Clock p ⇒  Double → Signal p () Double
> sawtooth freq                           = 
>   proc _ → do
>     osc sawtoothTable 0 ⤙ freq

Controller Curves =====================================================================================================
  controlDenormal is at the top of the food chain. It evaluates any Mapping, projecting result into a given range.

> controlDenormal        :: Mapping → (Double, Double) → Double → Double
> controlDenormal ping (lo, hi) dIn        = if ping.msBiPolar
>                                              then controlBiPolar ping dNorm
>                                              else controlUniPolar ping dNorm
>   where
>     fName                                = "controlDenormal"
>     msg                                  = T.unwords [fName, "invalid range", T.show (lo, hi)]
>
>     scale                                = profess (lo < hi) msg (hi - lo)
>     dNorm                                = (dIn - lo) / scale
>
> controlUniPolar        :: Mapping → Double → Double
> controlUniPolar ping dIn                 = if ping.msMax2Min
>                                              then control (1 - dIn)
>                                              else control dIn
>   where
>     control                              = case ping.msContinuity of
>                                              Linear     → controlLinear
>                                              Concave    → controlConcave
>                                              Convex     → controlConvex
>                                              Switch     → controlSwitch
>
> controlBiPolar         :: Mapping → Double → Double
> controlBiPolar ping dIn                  = dOut
>   where
>     -- bipolar concave/convex:
>     --   if positive, swap the left half to the opposite
>     --   if negative, swap the right one
>
>     swapCont           :: Continuity → Continuity
>     swapCont cIn                         = case cIn of
>                                              Concave → Convex
>                                              Convex  → Concave
>                                              _ → error $ unwords ["swapCont"]
>     (leftC, rightC)    :: (Continuity, Continuity)
>                                          = if ping.msContinuity == Concave || ping.msContinuity == Convex
>                                              then if ping.msMax2Min
>                                                     then (ping.msContinuity, swapCont ping.msContinuity)
>                                                     else (swapCont ping.msContinuity, ping.msContinuity)
>                                              else (ping.msContinuity, ping.msContinuity)
>     pingL                                = ping{msBiPolar = False, msContinuity = leftC}
>     pingR                                = ping{msBiPolar = False, msContinuity = rightC}
>     (addL, addR)                         = if ping.msMax2Min
>                                              then (0, -1)
>                                              else (-1, 0)
>     dOut
>       | ping.msContinuity == Switch      = (controlUniPolar ping dIn * 2) - 1
>       | dIn < 0.5                        = controlDenormal pingL (0.0, 0.5) dIn + addL
>       | otherwise                        = controlDenormal pingR (0.5, 1.0) dIn + addR
>

Type declarations =====================================================================================================

> data ResonanceType                       =
>   ResonanceNone
>   | ResonanceSVF
>   | ResonanceChamberlin deriving (Bounded, Enum, Eq, Show)
>
> data KernelSpec                          =
>   KernelSpec {
>     ksFc               :: Int
>   , ksQ                :: Int
>   , ksSr               :: Int
>   , ksFast             :: Bool
>   , ksLen              :: Int} deriving (Eq, Generic, Ord, Show)
>
> defKernelSpec          :: Bool → KernelSpec
> defKernelSpec bFast                      = KernelSpec 13_500 0 (fromIntegral stdSampleRate44_100) bFast 300
>
> instance HasTrie KernelSpec where
>   newtype (KernelSpec :->: b)            = KernelSpecTrie { unKernelSpecTrie :: Reg KernelSpec :->: b } 
>   trie                                   = trieGeneric KernelSpecTrie 
>   untrie                                 = untrieGeneric unKernelSpecTrie
>   enumerate                              = enumerateGeneric unKernelSpecTrie
>
> data Lowpass                             =
>   Lowpass {
>     lowpassType        :: ResonanceType
>   , lowpassKs          :: KernelSpec
>   } deriving (Eq, Show)
> lowpassFc, lowpassQ    :: Lowpass → Double
> lowpassFc lp                             = fromAbsoluteCents lp.lowpassKs.ksFc
> lowpassQ lp                              = fromIntegral      lp.lowpassKs.ksQ
>
> data CoeffsM2N2                          =
>   CoeffsM2N2 {
>     m2n2_b0            :: Double
>   , m2n2_b1            :: Double
>   , m2n2_b2            :: Double
>   , m2n2_a1            :: Double
>   , m2n2_a2            :: Double} deriving (Eq, Show)
>
> extractCoefficients    :: Complex Double → (Double, Double)
> extractCoefficients porz                 = (k1, k2)
>   where
>     mag                                  = magnitude porz
>     ph                                   = phase porz
>
>     k1                                   = - (2 * mag * cos ph)
>     k2                                   = mag * mag
>
> buildSystemM2N2        :: ([Complex Double], [Complex Double]) → CoeffsM2N2
> buildSystemM2N2 (zeros, poles)           =
>   let
>     (z0, p0)                             =
>       profess
>         (length zeros == 2 && length poles == 2)
>         "only 2x2 systems are supported in ResonanceTwoPoles"
>         (head zeros, head poles)
>     (b1, b2)                         = extractCoefficients z0
>     (a1, a2)                         = extractCoefficients p0
>     b0                               = (1 + a1 + a2) / 4
>   in
>     CoeffsM2N2 b0 b1 b2 a1 a2

r is the resonance radius, w0 is the angle of the poles and b0 is the gain factor

> indeedReplaceRadius    :: Bool
> indeedReplaceRadius                      = False
>
> pickZerosAndPoles      :: Double → Double → ([Complex Double], [Complex Double])
> pickZerosAndPoles initFc normQ           = (zeros, poles)
>   where
>     zeros, poles       :: [Complex Double]
>     zeros                                = [cis pi, cis pi]
>     poles                                = [p, conjugate p]
>     -- two identical zeros
>     -- two poles that are complex conjugates
>     p                                    =
>       mkPolar
>         (if indeedReplaceRadius
>            then 1 - normQ * sin (pi * initFc)
>            else normQ)
>         (2 * pi * initFc)
>     
> data ModCoefficients                     =
>   ModCoefficients {
>     xModEnvCo          :: !Double
>   , xModLfoCo          :: !Double
>   , xVibLfoCo          :: !Double}
>   deriving (Eq, Show)
> defModCoefficients     :: ModCoefficients
> defModCoefficients                       = ModCoefficients 0 0 0
>
> coAccess               :: ModDestType → ModTriple → Double
> coAccess md (ModTriple coPitch coFilterFc coVolume)
>                                          =
>   case md of
>     ToPitch            → coPitch
>     ToFilterFc         → coFilterFc
>     ToVolume           → coVolume
>     _                  → error $ unwords["coAccess: ModTriple only deals with ToPitch, ToFilterFc, and ToVolume"]                         
>
> data ModSignals                          = ModSignals !Double !Double !Double
> defModSignals          :: ModSignals
> defModSignals                            = ModSignals 0 0 0
>
> data LFO                                 =
>   LFO {
>     lfoDelay           :: !Double
>   , lfoFrequency       :: !Double
>   , lfoModTriple       :: !ModTriple}
>   deriving (Eq, Show)
>
> data Modulation                          =
>   Modulation {
>     mLowpass           :: Lowpass
>   , mModEnv            :: Maybe FEnvelope
>   , mModLfo            :: Maybe LFO
>   , mVibLfo            :: Maybe LFO
>   , toPitchCo          :: ModCoefficients
>   , toFilterFcCo       :: ModCoefficients
>   , toVolumeCo         :: ModCoefficients
>   , mModsMap           :: Map ModDestType [Modulator]}
>   deriving (Eq, Show)
>
> defModulation          :: Modulation
> defModulation                            =
>   Modulation
>     (Lowpass ResonanceNone (defKernelSpec True)) 
>     Nothing 
>     Nothing 
>     Nothing
>     defModCoefficients 
>     defModCoefficients 
>     defModCoefficients 
>     Map.empty
>
> data Effects                             =
>   Effects {
>     efChorus           :: !Double
>   , efReverb           :: !Double
>   , efPan              :: !Double}
>   deriving (Eq, Show)
>
> data FreeVerb =
>   FreeVerb
>   {
>       iiWetDryMix      :: Double
>     , iiG              :: Double
>     , iiGain           :: Double
>     , iiRoomSize       :: Double
>     , iiDamp           :: Double
>     , iiWet1           :: Double
>     , iiWet2           :: Double
>     , iiDry            :: Double
>     , iiWidth          :: Double
>     , iiCombDelayL     :: Array Word Word64
>     , iiCombDelayR     :: Array Word Word64
>     , iiCombLPL        :: Array Word FilterData
>     , iiCombLPR        :: Array Word FilterData
>     , iiAllPassDelayL  :: Array Word Word64
>     , iiAllPassDelayR  :: Array Word Word64
>   } deriving (Show, Eq, Ord)
>
> data FilterData =
>   FilterData
>   {
>       jGain            :: Double
>     , jChannelsIn      :: Word64
>     , jB               :: [Double]
>     , jA               :: [Double]
>   } deriving (Show, Eq, Ord)
>
> newOnePole             :: Double → FilterData
> newOnePole pole =
>   let
>     b0 = if pole > 0
>          then 1 - pole
>          else 1 + pole
>     a0 = 1
>     a1 = (-pole)
>   in
>     FilterData 1
>                2
>                [b0]
>                [a0, a1]
>
> makeFreeVerb           :: Double → Double → Double → FreeVerb
> makeFreeVerb roomSize damp width
>   | traceIf trace_MFV False = undefined
>   | otherwise =
>   let
>     wet = fvScaleWet * fvWetDryMix
>     dry = fvScaleDry * (1 - fvWetDryMix)
>     wet' = wet / (wet + dry)
>     dry' = dry / (wet + dry)
>     wet1 = wet' * (width/2 + 0.5)
>     wet2 = wet' * (1 - width) / 2
>
>     initCombDelay, initAllpassDelay
>                        :: Array Word Word64
>     initCombFilter     :: Array Word FilterData
>     windices           :: [Word]         = [0..7]
>
>     initCombDelay    = array (0,7) $ zip windices fvCombDelays
>     initAllpassDelay = array (0,3) $ zip windices fvAllpassDelays
>     initCombFilter =   array (0,7) $ zip windices (replicate 8 $ newOnePole 0.9)
>
>     fvWetDryMix     = 0.2
>     fvCoefficient   = 0.5
>     fvFixedGain     = 0.015;
>     fvScaleWet      = 3;
>     fvScaleDry      = 2;
>     fvScaleDamp     = 0.4;
>     fvScaleRoom     = 0.28
>     fvOffsetRoom    = 0.7
>     fvCombDelays       :: [Word64] = [1617, 1557, 1491, 1422, 1356, 1277, 1188, 1116]
>     fvAllpassDelays    :: [Word64] = [225, 556, 441, 341]
>
>   in
>     FreeVerb fvWetDryMix
>                  fvCoefficient
>                  fvFixedGain
>                  (roomSize * fvScaleRoom + fvOffsetRoom)
>                  (damp * fvScaleDamp)
>                  wet1
>                  wet2
>                  dry'
>                  width
>                  initCombDelay
>                  initCombDelay
>                  initCombFilter
>                  initCombFilter
>                  initAllpassDelay
>                  initAllpassDelay
>   where
>     fName                                = "makeFreeVerb"
>     trace_MFV                            = T.unwords [fName 
>                                              , "roomSize",        T.show roomSize
>                                              , "damp",            T.show damp
>                                              , "width",           T.show width]
>   
> eatFreeVerb            :: ∀ p . Clock p ⇒ FreeVerb → Signal p Double Double
> eatFreeVerb fv                           =
>     proc sinL → do
>       cdL0 ← comb (fv.iiCombDelayL ! 0) (fv.iiCombLPL ! 0) ⤙ sinL
>       cdL1 ← comb (fv.iiCombDelayL ! 1) (fv.iiCombLPL ! 1) ⤙ sinL
>       cdL2 ← comb (fv.iiCombDelayL ! 2) (fv.iiCombLPL ! 2) ⤙ sinL
>       cdL3 ← comb (fv.iiCombDelayL ! 3) (fv.iiCombLPL ! 3) ⤙ sinL
>       cdL4 ← comb (fv.iiCombDelayL ! 4) (fv.iiCombLPL ! 4) ⤙ sinL
>       cdL5 ← comb (fv.iiCombDelayL ! 5) (fv.iiCombLPL ! 5) ⤙ sinL
>       cdL6 ← comb (fv.iiCombDelayL ! 6) (fv.iiCombLPL ! 6) ⤙ sinL
>       cdL7 ← comb (fv.iiCombDelayL ! 7) (fv.iiCombLPL ! 7) ⤙ sinL
>
>       let sumL = cdL0+cdL1+cdL2+cdL3+cdL4+cdL5+cdL6+cdL7
>
>       let fp0L = sumL/8
>
>       fp1L ← allpass (fv.iiAllPassDelayL ! 0) ⤙ fp0L
>       fp2L ← allpass (fv.iiAllPassDelayL ! 1) ⤙ fp1L
>       fp3L ← allpass (fv.iiAllPassDelayL ! 2) ⤙ fp2L
>       fp4L ← allpass (fv.iiAllPassDelayL ! 3) ⤙ fp3L
>             
>       outA ⤙ fp4L
>
> comb                   :: ∀ p . Clock p ⇒ Word64 → FilterData → Signal p Double Double
> comb maxDel stkFilter                    =
>   proc sIn → do
>     rec
>       sOut ← vuDelayLine secs ⤙ sIn + sOut * jGain stkFilter
>     outA ⤙ sOut
>   where
>     sr                                   = rate (undefined :: p)
>     secs               :: Double         = fromIntegral maxDel/sr
> 
> allpass                :: ∀ p . Clock p ⇒ Word64 → Signal p Double Double
> allpass maxDel                           =
>   proc sIn → do
>     sOut ← delayLine secs ⤙ sIn
>     outA ⤙ sOut
>   where
>     sr                                   = rate (undefined :: p)
>     secs               :: Double         = fromIntegral maxDel/sr
>
> teclip, tfclip, tqclip, tvclip, ticlip, tpclip, tcclip, tbclip, taclip, tkclip, tdclip,
>   t1clip, t2clip, t3clip
>                        :: Int → Maybe Int
> tmclip, tnclip         :: Word → Maybe Word
>
> teclip i                                 = Just $ clip (-12_000, 12_000) i
> tfclip i                                 = Just $ clip (1_500, 13_500) i
> tqclip i                                 = Just $ clip (0, 960) i
> tvclip i                                 = Just $ clip (-960, 960) i
> ticlip i                                 = Just $ clip (0, 1_000) i
> tpclip i                                 = Just $ clip (-500, 500) i
> tcclip i                                 = Just $ clip (-12_000, 5_000) i
> tbclip i                                 = Just $ clip (-12_000, 8_000) i
> taclip i                                 = Just $ clip (-16_000, 4_500) i
> tkclip i                                 = Just $ clip (-1_200, 1_200) i
> tdclip i                                 = Just $ clip (0, 1_440) i
> tmclip w                                 = Just $ clip (0, qMidiWord128 - 1) w
> tnclip w                                 = Just $ clip (1, qMidiWord128 - 1) w
> t1clip i                                 = Just $ clip (-120, 120) i
> t2clip i                                 = Just $ clip (-99, 99) i
> t3clip i                                 = Just $ clip (0, 1_200) i
>
> freakRange             :: (Double, Double)
> freakRange                               = (20, 20_000)
>
> checkForNan            :: Double → Text → Double
> checkForNan y msg                        =
>   profess
>     (not $ isNaN y || isInfinite y || isDenormalized y || abs y > 200_000)
>     (msg `T.append` " bad Double = " `T.append` T.show y)
>     y

sampleUp returns power of 2 greater than OR EQUAL TO the input value (result at least 2**14)
sampleDown returns power of 2 less than OR EQUAL TO the input value (input enforced <= 2**31)
breakUp returns a list of integers approximating divisions of a floating point range

> sampleUp, sampleDown   :: Int → Int
> sampleUp i                               =
>   if i <= 0
>     then error "out of range for sampleUp"
>     else max 16_384 (head $ dropWhile (< i) (iterate' (* 2) 1))
> sampleDown i                             =
>   if i <= 0 || i > 2_147_483_648
>     then error "out of range for sampleDown"
>     else head $ dropWhile (> i) (iterate' (`div` 2) 2_147_483_648)
>
> breakUp                :: (Double, Double) → Double → Int → [Int]
> breakUp (xmin, xmax) base nDivs          =
>   let
>     (ymin, ymax) =
>       if base == 0
>         then (xmin, xmax)
>         else (logBase base xmin, logBase base xmax)
>     delta = (ymax - ymin) / fromIntegral nDivs
>     oper =
>       if base == 0
>         then id
>         else pow base
>   in
>     map (round . oper . (+ ymin) . (* delta) . fromIntegral) ([0..nDivs] :: [Int])

Control Functions =====================================================================================================

The use of following functions requires that their input is normalized between 0 and 1
(And you can count on the output being likewise normalized!)

> controlLinear          :: Double → Double
> controlLinear                            = id
>
> controlConcave, controlConvex
>                        :: Double → Double
> controlConcave doub
>   | doub >= 1                            = 1
>   | otherwise                            = quarterCircleTable VU.! truncate (doub * tableSize1024)
> controlConvex doub
>   | (1 - doub) >= 1                      = 0
>   | otherwise                            = 1 - (quarterCircleTable VU.! truncate ((1 - doub) * tableSize1024))
>
> controlSwitch          :: (Ord a1, Fractional a1, Num a2) ⇒ a1 → a2
> controlSwitch doub                       = if doub < 0.5
>                                              then 0
>                                              else 1

Control Functions helper - the quarter circle table! ==================================================================

> quarterCircleTable     :: VU.Vector Double
> quarterCircleTable                       = VU.unfoldrExactN qTableSize1024 nextTick 0
>   where
>     nextTick nevts                       =
>       let
>         cD             :: Double         = fromIntegral nevts / tableSize1024
>       in
>         (1 - sqrt (1 - cD*cD), nevts + 1)
>
> qTableSize1024         :: Int
> qTableSize1024                           = 1024
> tableSize1024          :: Double
> tableSize1024                            = fromIntegral qTableSize1024
>
> class Coeff a where
>   azero                :: a
>   acomplex             :: a → Complex Double
>   aamp                 :: a → Double
>   ascale               :: Double → a → a
>   aadd                 :: a → a → a
>   amul                 :: a → a → a
>   asqrt                :: a → a
>
> instance Coeff Double where
>   azero                :: Double
>   azero                                  = 0
>   acomplex             :: Double → Complex Double
>   acomplex                               = (:+ 0)
>   aamp                 :: Double → Double
>   aamp                                   = abs
>   ascale               :: Double → Double → Double
>   ascale                                 = amul
>   aadd                 :: Double → Double → Double
>   aadd x y                               = x + y
>   amul                 :: Double → Double → Double
>   amul x y                               = x * y
>   asqrt                :: Double → Double
>   asqrt                                  = sqrt
>
> instance Coeff (Complex Double) where
>   azero                :: Complex Double
>   azero                                  = 0
>   acomplex             :: Complex Double → Complex Double
>   acomplex                               = id
>   aamp                 :: Complex Double → Double
>   aamp                                   = magnitude
>   ascale               :: Double → Complex Double → Complex Double
>   ascale s                               = amul (s :+ 0)
>   aadd                 :: Complex Double → Complex Double → Complex Double
>   aadd x y                               = x + y
>   amul                 :: Complex Double → Complex Double → Complex Double
>   amul x y                               = x * y
>   asqrt                :: Complex Double → Complex Double
>   asqrt                                  = sqrt

Signals of interest ===================================================================================================

> sawtoothTable, triangleWaveTable, sineTable
>                        :: Table
> sawtoothTable                            = tableSinesN 16_384 
>                                                          [      1, 0.5  , 0.3
>                                                            , 0.25, 0.2  , 0.167
>                                                            , 0.14, 0.125, 0.111]
> triangleWaveTable                        = tableSinesN 16_384 
>                                                          [      1,  0, -0.5,  0,  0.3,   0
>                                                           , -0.25,  0,  0.2,  0, -0.167, 0
>                                                           ,  0.14,  0, -0.125]
> sineTable                                = tableSinesN 4096 [1]

The End