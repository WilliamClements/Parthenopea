> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE ScopedTypeVariables #-}
> {-# LANGUAGE UnicodeSyntax #-}

Baking
William Clements
December 16, 2022

> module PLib.Music.Baking (
>          bakedJingle
>        , measureBakes
>        , sampleBakes
>        , bake4Measuring
>        , bake4Sampling
>        , bakeOps
>        , checkMeasureOk ) where
>
> import Data.Array.Unboxed
> import Data.List ( sortOn )
> import qualified Data.Text               as T
> import qualified Data.Vector.Strict      as VB
> import Debug.Trace
> import Euterpea.Music
> import PLib.Debug
> import PLib.Music.Siren
> import PLib.Music.SirenWork
> import PLib.SoundFont.Directives
> import PLib.SoundFont.Scoring ( scoreOnsets )
> import PLib.SoundFont.Utility
> import System.Random ( mkStdGen )
  
Baking ================================================================================================================
       a framework for aleatory composition

> type Baking = (BakingMetrics, VB.Vector (Double, Music1))

The progress of the algorithm is expressed in above pair.

> -- from a list of contexts, assemble sections, and produce a
> -- music "channel" array (with size numChannels)
> consumeBakes           :: Directives → [Bake] → VB.Vector (Double, Music1)
> consumeBakes dives bakes                 = profess
>                                              (checkJobOk bm)
>                                              "consumeBakes checkJobOk"
>                                              ms
>   where
>     (bm, ms)                             = buildChannels dives bakes
>
> measureBakes           :: Directives → [Bake] → Array Int Int
> measureBakes dives bakes                 = profess
>                                              (checkJobOk bm && checkMeasureOk bm)
>                                              "measureBakes checkJobOk"
>                                              bm.sHistogram
>   where
>     (bm, _)                              = buildChannels dives bakes
>
> sampleBakes            :: [Bake] → Array Int Int
> sampleBakes bakes                        = scoreOnsets bakingBins (map bOnset bakes)
>
> bakedJingle            :: Directives → Int → Music1
> bakedJingle dives seed                   = removeZeros
>                                            $ instrument Percussion
>                                            $ chordFromArray
>                                            $ bake4Consumption dives seed
>
> bake4Consumption       :: Directives → Int → VB.Vector (Double, Music1)
> bake4Consumption dives seed              = consumeBakes dives 
>                                            $ zipWith (\x y → y{bIx = x}) [0..]
>                                            $ sortOn bOnset
>                                            $ bakeUtility seed
>
> bake4Measuring         :: Directives → Int → Array Int Int
> bake4Measuring dives seed                = measureBakes dives
>                                            $ zipWith (\x y → y{bIx = x}) [0..]
>                                            $ sortOn bOnset
>                                            $ bakeUtility seed
>
> bake4Sampling          :: Int → Array Int Int
> bake4Sampling seed                       = sampleBakes
>                                            $ bakeUtility seed
>
> bakeOps                :: Directives → IO ()
> bakeOps dives                           = do
>   let vm                                 = bake4Consumption dives 100
>   let vi                                 = bake4Measuring dives 100
>   traceIO $ show vm
>   traceIO $ show vi
>   return ()
>
> bakeUtility            :: Int → [Bake]
> bakeUtility seed                         = map rs2Bake
>                                            $ take (round numSections)
>                                            $ randomNormSets 7
>                                            $ mkStdGen seed

Urns ==================================================================================================================

"Bakes" - -urns- are accessed in onset time order. After its musical "blast" has been accepted, an urn becomes an
-inn-. Why? A sort of lowpass filter mitigates problem of too many events happening at one time - I.E. we skip
excessively simultaneous Bakes. The inns list provides an active Bakes count at any point in time, so it is instead
accessed in end time order.

> buildChannels          :: Directives → [Bake] → Baking
> buildChannels dives bakes                = build bakes [] (newBakingMetrics, newMusic)
>   where
>     build              :: [Bake] → [Bake] → Baking → Baking
>     build [] [] baking                   = baking
>     build (urn:urns) [] baking           = tryUrn urn urns [] baking
>     build [] (inn:inns) baking           = retireInn inn [] inns baking
>     build (urn:urns) (inn:inns) baking
>       | computeEnd inn.bOnset 1.0 < urn.bOnset
>                                          = retireInn inn (urn:urns) inns baking
>       | otherwise                        = tryUrn urn urns (inn:inns) baking
>
>     retireInn, tryUrn, acceptUrn, skipUrn
>                        -- target  urns     inns      old      new
>                        :: Bake → [Bake] → [Bake] → Baking → Baking
>
>     retireInn _                          = build
>
>     tryUrn urn urns inns baking
>       | skipThreshold >= length inns     = acceptUrn urn urns inns baking
>       | otherwise                        = skipUrn   urn urns inns baking
>
>     acceptUrn urn urns inns baking       =
>       profess
>         (checkUrnOk urn)
>         "checkUrnOk rejected"
>         (build urns (sortOn bOnset (urn:inns)) (acceptSection urn baking))
>                 
>     skipUrn urn urns inns baking         = build urns inns (skipSection urn baking)
>               
>     skipSection        :: Bake → Baking → Baking
>     skipSection urn (bm, ms)             = (skipMetrics bm (bOnset urn), ms)
>
>     acceptSection      :: Bake → Baking → Baking
>     acceptSection urn (bm, ms)           = (bm', ms')
>       where
>         chan                             = urn.bIx `mod` numChannels
>         inst                             = fst urn.bWch
>         rng                              = snd urn.bWch
>
>         durSoFar       :: Double
>         ss             :: SectionSpec
>         addm           :: Music1
>
>         durSoFar                         = fst (ms VB.! chan)
>         ss                               = calibrateSection durSoFar urn
>         addm                             =
>           generateSection urn.bSnd urn.bVol ss inst rng urn.bXpose urn.bSweep
>         ms'                              = appendSection ms chan addm
>
>         -- statskeeping
>         bm'                              = acceptMetrics bm ss urn.bOnset
>                   
>     appendSection      :: VB.Vector (Double, Music1)
>                           → Int
>                           → Music1
>                           → VB.Vector (Double, Music1)
>     appendSection ms chan addm           = ms VB.// [(chan, (newDur, newm))]
>       where
>         (oldDur, oldm)                   = ms VB.! chan
>         (newDur, newm)                   = (oldDur + fromRational (dur addm), oldm :+: addm)
>
>     calibrateSection   :: Double → Bake → SectionSpec
>     calibrateSection durSoFar urn        = ((restDur, restTempo), (fillDur, fillTempo))
>       where
>         restDur, restTempo, fillDur, fillTempo
>                        :: Double
>
>         -- use rest to pass the time until our onset
>         restDur                          = urn.bOnset - durSoFar
>         restTempo                        = 1.0
>
>         -- meat part of the section
>         fillDur                          = 1.0
>         fillTempo                        = urn.bTempo
>
>     generateSection    :: NPInstrumentName
>                           → Volume
>                           → SectionSpec
>                           → InstrumentName
>                           → (AbsPitch, AbsPitch)
>                           → Double
>                           → Double
>                           → Music1
>     generateSection sound vol ss inst rng dXp sweep
>                                          = theRest :+: (thePercFill :=: theInstFill)
>       where
>         restDur, fillDur, fillTempo
>                        :: Double
>         fillBeats      :: Int                 
>
>         ((restDur, _), (fillDur, fillTempo))
>                                          = ss
>         fillBeats                        = round (fillDur * fillTempo * 3.0 / 4.0)
>
>         theRest, thePercFill, theInstFill
>                        :: Music1
>         theRest                          = rest $ approx restDur
>         thePercFill                      =
>           makePercFill dives sound (approx (0.5/fillTempo)) (fractionOf (stdLoudness vol) 1.25) (approx fillDur)
>         theInstFill                      =
>           instrument inst $ makeInstFill fillBeats rng dXp sweep (fractionOf (stdLoudness vol) 0.60)
>
> makePercFill           :: Directives → NPInstrumentName → Rational → StdLoudness → Dur → Music1
> makePercFill dives npi beats loud durP  = bandPart (makeNonPitched loud) m
>   where
>     m                                    =
>       if dives.skipGlissandi
>         then rest durP
>         else roll durP ((perc $ forcePitchToPerc npi) beats)
>
> makeInstFill           :: Int → (AbsPitch, AbsPitch) → Double → Double → StdLoudness → Music1
> makeInstFill beats (lo, hi) dXp _ loud   = note (qn * toRational beats) (p, [Volume (stdVelocity loud)])
>   where
>     p                  :: Pitch          = pitch $ lo + round (dXp * fromIntegral (hi - lo))
>
> checkMeasureOk         :: BakingMetrics → Bool
> checkMeasureOk bm
>   | traceNot trace_CMO False             = undefined
>   | otherwise                            = True
>   where
>     trace_CMO                            = T.unwords ["\ncheckMeasureOk", T.show bm.sHistogram]
>
> checkJobOk             :: BakingMetrics → Bool
> checkJobOk bm
>   | traceNot trace_CBO False             = undefined
>   | otherwise                            = True
>   where
>     trace_CBO                            =
>       T.unwords
>         [ "checkJobOk",                  T.show $ safeAverage bm.sAccumSkipped bm.sSkipped
>         , "avg baked start",             T.show $ safeAverage bm.sAccumBaked bm.sBaked]
>
>     safeAverage        :: Double → Int → Double
>     safeAverage dd n
>       | n == 0                           = 0
>       | otherwise                        = dd / fromIntegral n
>
> checkUrnOk             :: Bake → Bool
> checkUrnOk urn
>   | traceNot trace_CUO False             = undefined
>   | otherwise                            = True
>   where
>     trace_CUO                            = T.unwords ["checkUrnOk", T.show urn]
>
> checkZListOk           :: [(Int,  Int)] → Bool
> checkZListOk zlist
>   | traceNot trace_CZLO False            = undefined
>   | otherwise                            = True
>   where
>     trace_CZLO                           = T.unwords ["checkZListOK", T.show zlist]
>
> acceptMetrics          :: BakingMetrics → SectionSpec → Double → BakingMetrics
> acceptMetrics bm ss os                   = bm { sBaked      = baked'
>                                               , sRestDur    = restDur'
>                                               , sFillDur    = fillDur'
>                                               , sAccumBaked = accum'
>                                               , sHistogram  = hst'}
>   where
>     restDur, fillDur   :: Double
>     ((restDur, _), (fillDur, _))         = ss
>     baked'                               = bm.sBaked        + 1
>     restDur'                             = bm.sRestDur      + restDur
>     fillDur'                             = bm.sFillDur      + fillDur
>     accum'                               = bm.sAccumBaked   + os
>     zlist                                = quantize bm.sHistogram os fillDur
>     hst'                                 = profess
>                                              (checkZListOk zlist)
>                                              "Bad ZList"
>                                              (bm.sHistogram // zlist)
>
>     quantize           :: Array Int Int → Double → Double → [(Int,  Int)]
>     quantize hst o du                    = [(x, (hst!x) + 1) | x ← [fk..gk]]
>       where
>         fk, gk         :: Int
>         fk                               = histSelect o
>         gk                               = histSelect $ computeEnd o du - 0.000001
>
>     histSelect         :: Double → Int
>     histSelect o                         = floor $ o * fromIntegral bakingBins / songLength
>
> skipMetrics            :: BakingMetrics → Double → BakingMetrics
> skipMetrics bm accm                      = bm { sSkipped      = bm.sSkipped      + 1
>                                               , sAccumSkipped = bm.sAccumSkipped + accm}
>
> rs2Bake                :: [Double] → Bake
> rs2Bake rs
>   | length rs >= 7                       = Bake {
>                                              bIx       = 0
>                                            , bWch      = denormVector     (head rs)     vChoiceI
>                                            , bOnset    = denorm           (rs!!1)       (0, songLength)
>                                            , bXpose    = denorm           (rs!!2)       (0.2, 0.8)
>                                            , bSnd      = denormVector     (rs!!3)       vChoiceP
>                                            , bVol      = round $ denorm   (rs!!4)       (60, 100)
>                                            , bTempo    = denorm           (rs!!5)       (2, 5)
>                                            , bSweep    = denorm           (rs!!6)       (-6, 6)}
>   | otherwise                            =
>     invokeError $ T.unwords [fName, "insufficiently sized randoms list", T.show $ length rs]
>     where
>       fName                              = "rs2Bake"
>
>       vChoiceI         :: Array Int (InstrumentName, (AbsPitch, AbsPitch))
>       vChoiceI                           = selectRanged choices
>       vChoiceP         :: Array Int NPInstrumentName
>       vChoiceP                           = listArray (0, length curatedP - 1) curatedP
>
>       okP                                = [fst percPitchRange .. snd percPitchRange]
>       curatedP                           = filter (not . flip elem blacklist) okP
>
>       choices = [  Piccolo,         Oboe,      AltoSax,             Trumpet
>                  , Trombone,        Marimba,   Vibraphone,          ElectricGuitarJazz
>                  , OrchestralHarp,  SlapBass1, HonkyTonkPiano,      Harpsichord
>                  , HammondOrgan,    Violin,    Tuba]
>       blacklist        :: [NPInstrumentName] = map fromEnum [MuteCuica, OpenCuica, LongWhistle, ShortWhistle, Vibraslap]
>
> computeEnd             :: Double → Double → Double
> computeEnd onset durE                    = min songLength (onset + durE)
  
Definitions ===========================================================================================================

> data Bake                                =
>   Bake {
>       bIx              :: Int
>     , bWch             :: (InstrumentName, (AbsPitch, AbsPitch))
>     , bOnset           :: Double
>     , bXpose           :: Double
>     , bSnd             :: NPInstrumentName
>     , bVol             :: Volume
>     , bTempo           :: Double
>     , bSweep           :: Double} deriving (Show, Eq, Ord)
>
> type TimeSpec                            = (Double, Double)
> type SectionSpec                         = (TimeSpec, TimeSpec)
>
> data BakingMetrics                       =
>   BakingMetrics {
>       sSkipped         :: Int
>     , sBaked           :: Int
>     , sRestDur         :: Double
>     , sFillDur         :: Double
>     , sAccumBaked      :: Double
>     , sAccumSkipped    :: Double
>     , sHistogram       :: Array Int Int} deriving (Show, Eq, Ord)
>
> newBakingMetrics       :: BakingMetrics
> newBakingMetrics                         = BakingMetrics 0 0 0 0 0 0 (array (0, eb) [(x, 0) | x ← [0..eb]])
>   where
>     eb                                   = bakingBins - 1
> newMusic               :: VB.Vector (Double, Music1)
> newMusic                                 = VB.replicate numChannels (0, rest 0)
>
> songLength, numSections
>                        :: Double
> songLength                               = 32.0      -- 64 seconds
> numSections                              = 512.0
>
> numChannels, skipThreshold, bakingBins
>                        :: Int
> numChannels                              = 7
> skipThreshold                            = 16
> bakingBins                               = 64

The End