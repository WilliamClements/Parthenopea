> {-# LANGUAGE Arrows #-}
> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE UnicodeSyntax #-}

Zone
William Clements
February 15, 2026

> module PLib.Repro.Zone (
>          accessPreZone
>        , accessPreZones
>        , analyzeDevEnv
>        , AppliedLimits(..)
>        , applyEnvBank
>        , bankDevEnvs
>        , ChangeEar(..)
>        , defApplied
>        , defZone
>        , effPZShdr
>        , emitDevEnv
>        , envAsDiscreteSig
>        , extractSampleKey
>        , extractSpace
>        , extractZoneKey
>        , formDigest
>        , isLeftPZ
>        , isRightPZ
>        , isStereoInst
>        , isStereoPZ
>        , layoutDevEnv
>        , LazyI
>        , makeDevEnv
>        , makeMono
>        , makePreZone
>        , normalizeLooping
>        , okGMRanges
>        , prepareDevEnv
>        , PreZone(..)
>        , receiveRecon
>        , Recon(..)
>        , resolvePreZone
>        , SFZone(..)
>        , wasSwitchedToMono
>        , wordB
>        , wordI
>        , wordS
>        , ZoneDigest(..) ) where
>
> import qualified Codec.SoundFont         as F
> import Control.Applicative
> import Control.Lens
> import qualified Data.Audio              as A
> import qualified Data.Bifunctor          as BF
> import Data.Foldable
> import qualified Data.IntMap.Lazy        as LazyI
> import Data.IntSet ( IntSet )
> import qualified Data.Map.Strict         as Map
> import Data.Maybe
> import Data.Text ( Text )
> import qualified Data.Text               as T
> import qualified Data.Vector.Unboxed     as VU
> import Euterpea.IO.Audio.Basics ( outA )
> import Euterpea.IO.Audio.BasicSigFuns ( envLineSeg )
> import Euterpea.IO.Audio.Types
> import PLib.Debug
> import PLib.Music.Siren
> import PLib.Repro.Discrete
> import PLib.Repro.DiscreteWork
> import PLib.Repro.Modulation
> import PLib.Repro.ZoneWork
> import PLib.SoundFont.Directives
> import PLib.SoundFont.SFSpec
> import PLib.SoundFont.Utility
>
> type LazyI                               = LazyI.IntMap
>
> data SFZone =
>   SFZone {
>     zInstIndex         :: Maybe Word
>   , zKey               :: Maybe Word
>   , zVel               :: Maybe Word
>   , zInitAtten         :: Maybe Int
>   , zCoarseTune        :: Maybe Int
>   , zFineTune          :: Maybe Int
>   , zSampleIndex       :: Maybe Word
>   , zSampleMode        :: Maybe A.SampleMode
>   , zScaleTuning       :: Maybe Int
>   , zExclusiveClass    :: Maybe Word
>
>   , zDelayVolEnv       :: Maybe Int
>   , zAttackVolEnv      :: Maybe Int
>   , zHoldVolEnv        :: Maybe Int
>   , zDecayVolEnv       :: Maybe Int
>   , zSustainVolEnv     :: Maybe Int 
>   , zReleaseVolEnv     :: Maybe Int
>
>   , zChorus            :: Maybe Int
>   , zReverb            :: Maybe Int
>   , zPan               :: Maybe Int
>
>   , zRootKey           :: Maybe Word
>
>   , zModLfoToPitch     :: Maybe Int
>   , zVibLfoToPitch     :: Maybe Int
>   , zModEnvToPitch     :: Maybe Int
>   , zInitFc            :: Maybe Int
>   , zInitQ             :: Maybe Int
>   , zModLfoToFc        :: Maybe Int
>   , zModEnvToFc        :: Maybe Int
>   , zModLfoToVol       :: Maybe Int
>   , zDelayModLfo       :: Maybe Int
>   , zFreqModLfo        :: Maybe Int
>   , zDelayVibLfo       :: Maybe Int
>   , zFreqVibLfo        :: Maybe Int
>   , zDelayModEnv       :: Maybe Int
>   , zAttackModEnv      :: Maybe Int
>   , zHoldModEnv        :: Maybe Int
>   , zDecayModEnv       :: Maybe Int
>   , zSustainModEnv     :: Maybe Int
>   , zReleaseModEnv     :: Maybe Int
>   , zKeyToModEnvHold   :: Maybe Int
>   , zKeyToModEnvDecay  :: Maybe Int
>   , zKeyToVolEnvHold   :: Maybe Int
>   , zKeyToVolEnvDecay  :: Maybe Int
>
>   , zModulators        :: [Modulator]}
>   deriving (Eq, Show)
> defZone                :: SFZone
> defZone                                  = SFZone 
>   Nothing Nothing
>   Nothing Nothing Nothing Nothing
>   Nothing Nothing Nothing Nothing
>
>   Nothing Nothing Nothing Nothing
>   Nothing Nothing
>
>   Nothing Nothing Nothing
>     
>   Nothing
> 
>   Nothing Nothing Nothing Nothing
>   Nothing Nothing Nothing Nothing
>   Nothing Nothing Nothing Nothing
>   Nothing Nothing Nothing Nothing
>   Nothing Nothing Nothing Nothing
>   Nothing Nothing
>
>   []
>
> data ChangeEarItem                       = MakeMono deriving Eq
> data ChangeEar a                         =
>   ChangeEar {
>     ceSource           :: a
>   , ceChanges          :: [ChangeEarItem]} deriving Eq
>
> data PreZone                             =
>   PreZone {
>     pzWordF            :: !Int
>   , pzWordS            :: !Word
>   , pzWordI            :: !Word
>   , pzWordB            :: !Word
>   , pzDigest           :: ZoneDigest
>   , pzSFZone           :: SFZone
>   , pzChanges          :: ChangeEar F.Shdr
>   , pzRecon            :: Maybe Recon}
> instance Show PreZone where
>   show pz                                =
>     unwords ["PreZone", show (pz.pzWordF, pz.pzWordS, pz.pzWordI, pz.pzWordB), show pz.pzDigest]
> makePreZone            :: Int → Word → Word → ZoneDigest → F.Shdr → PreZone
> makePreZone wF wI bix digest shdr        =
>   PreZone
>     wF (fromJust digest.zdSampleIndex) wI bix 
>      digest defZone (ChangeEar shdr [])
>      Nothing
>     
> accessPreZone          :: Text → LazyI PreZone → Int → PreZone
> accessPreZones         :: Text → LazyI PreZone → IntSet → LazyI PreZone
> accessPreZone tag pzdb bix                =
>   fromJust $ (bix `LazyI.lookup` pzdb)
>              <|> invokeError (T.unwords ["accessPreZone", tag, "Nothing at bix", T.show bix])
> accessPreZones tag pzdb                  = LazyI.fromSet (accessPreZone tag pzdb)
>
> wordS, wordI, wordB    :: PreZone → Int
> wordS pz                                 = fromIntegral pz.pzWordS
> wordI pz                                 = fromIntegral pz.pzWordI
> wordB pz                                 = fromIntegral pz.pzWordB
> makeMono               :: PreZone → PreZone
> makeMono pz@PreZone{pzChanges}           = pz{pzChanges = pzChanges{ceChanges = MakeMono : pzChanges.ceChanges}}
> wasSwitchedToMono      :: PreZone → Bool
> wasSwitchedToMono PreZone{pzChanges}     = MakeMono `elem` pzChanges.ceChanges
> showPreZones           :: [PreZone] → Text
> showPreZones pzs                         = T.show $ map pzWordB pzs
> showBad                :: PreZone → Text
> showBad pz                               = T.show (pz.pzWordB, (pz.pzDigest.zdKeyRange, pz.pzDigest.zdVelRange))
>
> isStereoPZ, isLeftPZ, isRightPZ
>                        :: PreZone → Bool
> isStereoPZ pz                            = isLeftPZ pz || isRightPZ pz
> isLeftPZ pz                              = SampleTypeLeft == toSampleType (effPZShdr pz).sampleType
> isRightPZ pz                             = SampleTypeRight == toSampleType (effPZShdr pz).sampleType
>
>
> extractSampleKey       :: PreZone → PreSampleKey
> extractSampleKey pz                      = PreSampleKey pz.pzWordF pz.pzWordS
> extractInstKey         :: PreZone → PerGMKey
> extractInstKey pz                        = stdPerGMKey pz.pzWordF (fromIntegral pz.pzWordI)
> extractZoneKey         :: PreZone → PreZoneKey
> extractZoneKey pz                        =
>   PreZoneKey pz.pzWordF pz.pzWordI pz.pzWordB pz.pzWordS
> extractSpace           :: PreZone → [Maybe (Word, Word)]
> extractSpace pz                          = [pz.pzDigest.zdKeyRange, pz.pzDigest.zdVelRange, chans]
>   where
>     chans
>       | isLeftPZ pz                      = Just (0, 0)
>       | isRightPZ pz                     = Just (1, 1)
>       | otherwise                        = Just (0, 1)
>
> effPZShdr              :: PreZone → F.Shdr
> effPZShdr PreZone{pzChanges}             =
>   if MakeMono `elem` pzChanges.ceChanges
>     then pzChanges.ceSource{F.sampleType = fromSampleType SampleTypeMono, F.sampleLink = 0}
>     else pzChanges.ceSource
>
> isStereoInst           :: [PreZone] → Bool
> isStereoInst zs                          = isJust $ find isStereoPZ zs
>
> data ZoneDigest                          =
>   ZoneDigest {
>     zdKeyRange         :: Maybe (Word, Word)
>   , zdVelRange         :: Maybe (Word, Word)
>   , zdPan              :: Maybe Int
>   , zdSampleIndex      :: Maybe Word
>   , zdSampleMode       :: Maybe A.SampleMode
>   , zdStart            :: !Int
>   , zdEnd              :: !Int
>   , zdStartLoop        :: !Int
>   , zdEndLoop          :: !Int} deriving (Eq, Show)
> defDigest              :: ZoneDigest
> defDigest                                = ZoneDigest Nothing Nothing Nothing Nothing Nothing 0 0 0 0
> formDigest             :: [F.Generator] → ZoneDigest
> formDigest                               = foldr inspectGen defDigest
>   where
>     inspectGen         :: F.Generator → ZoneDigest → ZoneDigest 
>     inspectGen (F.KeyRange i j)                          zd
>                                          = zd {zdKeyRange = Just(i, j)}
>     inspectGen (F.VelRange i j)                          zd
>                                          = zd {zdVelRange = Just(i, j)}
>     inspectGen (F.Pan i)                                 zd
>                                          = zd {zdPan = Just i}
>     inspectGen (F.SampleIndex w)                         zd
>                                          = zd {zdSampleIndex = Just w}
>     inspectGen (F.SampleMode m)                          zd
>                                          = zd {zdSampleMode = Just m}
>
>     inspectGen (F.StartAddressCoarseOffset i)            zd
>                                          = zd {zdStart = zd.zdStart + 32_768 * i}
>     inspectGen (F.StartAddressOffset i)                  zd
>                                          = zd {zdStart = zd.zdStart + i}
>     inspectGen (F.EndAddressCoarseOffset i)              zd
>                                          = zd {zdEnd = zd.zdEnd + 32_768 * i}
>     inspectGen (F.EndAddressOffset i)                    zd
>                                          = zd {zdEnd = zd.zdEnd + i}
>
>     inspectGen (F.LoopStartAddressCoarseOffset i)        zd
>                                          = zd {zdStartLoop = zd.zdStartLoop + 32_768 * i}
>     inspectGen (F.LoopStartAddressOffset i)              zd
>                                          = zd {zdStartLoop = zd.zdStartLoop + i}
>     inspectGen (F.LoopEndAddressCoarseOffset i)          zd
>                                          = zd {zdEndLoop = zd.zdEndLoop + 32_768 * i}
>     inspectGen (F.LoopEndAddressOffset i)                zd
>                                          = zd {zdEndLoop = zd.zdEndLoop + i}
>
>     inspectGen _ zd                      = zd
> okGMRanges             :: ZoneDigest → Bool
> okGMRanges zd                            = rOk
>   where
>     infinite                             = (0, qMidiWord128 - 1)
>
>     kLim                                 = fromMaybe infinite zd.zdKeyRange
>     vLim                                 = fromMaybe infinite zd.zdVelRange
>
>     rOk                                  = okRange kLim && okRange vLim
>     okRange (j, k)                       = (0 <= j) && j <= k && k < qMidiWord128

Map a sample's index (time) range, including the loop indices, into the unit interval.
This simplifies life for eutDriver.

> normalizeLooping       :: Recon → (Double, Double)
> normalizeLooping r                       = ((loopst - fullst) / denom, (loopen - fullst) / denom)
>   where
>     a                  :: AppliedLimits  = r ^. rApplied
>
>     denom, fullen, fullst, loopen, loopst
>                        :: Double
>
>     (fullst, fullen)                     = BF.bimap fromIntegral fromIntegral (a ^. rStart, a ^. rEnd)                        
>     (loopst, loopen)                     = BF.bimap fromIntegral fromIntegral (a ^. rLoopStart, a ^. rLoopEnd)
>     denom                                = fullen - fullst

reconcile zone and sample header ======================================================================================
   resolveRecon squirrels away a Recon for later retrieval by receiveRecon

> receiveRecon           :: SynthSwitches → PreZone → NoteVK → Recon
> receiveRecon sw pz notevk                =
>   let
>     recon                                = deJust "receiveRecon" pz.pzRecon
>     z                                    = pz.pzSFZone
>   in
>     recon & (rEffects ?~ deriveEffects sw (recon ^. rM8n) z.zChorus z.zReverb z.zPan notevk)
>
> resolvePreZone         :: SynthSwitches → PreZone → Recon
> resolvePreZone sw pz
>   | traceIf trace_RPZ False              = undefined
>   | otherwise                            = reconL
>   where
>     fName                                = "resolvePreZone"
>     trace_RPZ                            = T.unwords [fName, T.show zd, T.show (reconL ^. rApplied)]
>
>     zd                                   = pz.pzDigest
>     z                                    = pz.pzSFZone
>     shdr                                 = effPZShdr pz
>     
>     rrVolEnv, rrModEnv                   :: Maybe DevEnv
>     (rrVolEnv, rrModEnv)                 = (vol, mod)
>       where
>         vol                              =
>           if sw.useEnvelopes
>             then makeDevEnvForZone pz VolumeEnv >>= prepareDevEnv
>             else Nothing
>         mod                              =
>           if sw.useEnvelopes && any isJust [z.zModEnvToPitch, z.zModEnvToFc]
>             then let
>                    modType               =
>                      ModulationEnv $ fromJust $ makeModTriple (Just (z.zModEnvToPitch, z.zModEnvToFc))
>                  in
>                    makeDevEnvForZone pz modType >>= prepareDevEnv
>             else Nothing
>
>     makeModTriple                        =
>       let
>         go toPitch toFilterFc            = Just (deriveModTriple toPitch toFilterFc Nothing)
>       in
>         maybe Nothing (uncurry go)
>
>     m8n                                  = resolveModulation sw rrModEnv z
>
>     reconL                               =
>       Recon
>         (fromMaybe A.NoLoop z.zSampleMode)
>         (fromIntegral shdr.sampleRate)
>
>         (AppliedLimits
>                     ((+) (fromIntegral shdr.start)        zd.zdStart)
>                     ((+) (fromIntegral shdr.end)          zd.zdEnd)
>                     ((+) (fromIntegral shdr.startLoop)    zd.zdStartLoop)
>                     ((+) (fromIntegral shdr.endLoop)      zd.zdEndLoop))
>         
>         (fromIntegral $ fromMaybe shdr.originalPitch z.zRootKey)
>         (fromMaybe 100 z.zScaleTuning)
>         (reconAttenuation z.zInitAtten)
>         (rrVolEnv, rrModEnv)
>         (if sw.usePitchCorrection
>            then Just $ reconPitchCorrection shdr.pitchCorrection z.zCoarseTune z.zFineTune
>            else Nothing)
>         m8n
>         Nothing
>
>     reconPitchCorrection
>                        :: Int → Maybe Int → Maybe Int → Double
>     reconPitchCorrection sub mps mpc     = fromMaybe ((fromCents . fromIntegral) sub) (fromCents' mps mpc)
>
>     reconAttenuation   :: Maybe Int → Double
>     reconAttenuation _                   = if sw.useAttenuation
>                                              then maybe 0 fromIntegral z.zInitAtten
>                                              else 0
> resolveModulation      :: SynthSwitches → Maybe DevEnv → SFZone → Modulation
> resolveModulation sw nModEnv z           = resolveMods
>                                              m8n
>                                              z.zModulators
>                                              (if sw.useDefModulators then defaultMods else [])
>   where
>     m8n                                  = Modulation
>                                              (Lowpass resonanceType curKernelSpec)
>                                              nModLfo
>                                              nVibLfo
>                                              (summarize ToPitch)
>                                              (summarize ToFilterFc)
>                                              (summarize ToVolume)
>                                              Map.empty
>     curKernelSpec                        =
>       KernelSpec
>         (fromMaybe 13_500 z.zInitFc)
>         (fromMaybe 0 z.zInitQ)
>         1 
>         True
>         (-1) -- must always be replaced
>
>     resonanceType                        = ResonanceSVF
>     nModLfo, nVibLfo   :: Maybe LFO
>     nModLfo                              =
>       deriveLFO z.zDelayModLfo z.zFreqModLfo z.zModLfoToPitch z.zModLfoToFc z.zModLfoToVol
>     nVibLfo            :: Maybe LFO      =
>       deriveLFO z.zDelayVibLfo z.zFreqVibLfo z.zVibLfoToPitch Nothing Nothing
>
>     summarize          :: ModDestType → ModCoefficients
>     summarize toWhich                    =
>       ModCoefficients
>         (coAccess toWhich $ maybe defModTriple (fromJust . getModTriple . _deEnvType)       nModEnv)
>         (coAccess toWhich $ maybe defModTriple lfoModTriple                                 nModLfo)
>         (coAccess toWhich $ maybe defModTriple lfoModTriple                                 nVibLfo)
>
>     deriveLFO          :: Maybe Int → Maybe Int → Maybe Int → Maybe Int → Maybe Int → Maybe LFO
>     deriveLFO del mfreq toPitch toFilterFc toVolume
>                                          =
>       if sw.useLFO && anyJust
>         then Just $ LFO (fromTimecents del)
>                         (fromAbsoluteCents $ fromMaybe 0 mfreq)
>                         (deriveModTriple toPitch toFilterFc toVolume)
>         else Nothing
>       where
>         anyJust                          = isJust toPitch || isJust toFilterFc || isJust toVolume
>
> deriveEffects          :: SynthSwitches → Modulation → Maybe Int → Maybe Int → Maybe Int → NoteVK → Effects
> deriveEffects sw m8n mChorus mReverb mPan notevk
>                                          = Effects 
>                                             (dChorus / 1000) 
>                                             (dReverb / 1000) 
>                                                (dPan / 1000)
>   where
>     dChorus            :: Double         =
>       if sw.useChorus
>         then maybe 0 fromIntegral mChorus + evaluateMods ToChorus m8n.mModsMap notevk
>         else 0
>     dReverb            :: Double         =
>       if sw.useReverb
>         then maybe 0 fromIntegral mReverb + evaluateMods ToReverb m8n.mModsMap notevk
>         else 0
>     dPan               :: Double         =
>       if sw.usePan
>         then maybe 0 fromIntegral mPan
>         else 0

volume and modulation envelopes =======================================================================================
Implement the SoundFont envelope model with specified:
  1. delay time                      0 → 0
  2. attack time                     0 → 1
  3. hold time                       1 → 1
  4. decay time (ratio)              1 → sus
  5. sustain level                   ---
  6. release time (ratio)            sus → 0
          ______
         /      \
        /        \_____   5
       /               \
      /                 \
  ___/                   \
   1    2    3  4      6

Feeds Euterpea's straight-line envelope generator with amp levels versus the following time phases:
   delay
   attack
   hold
   decay
   sustain
   release
   drop0 (smooths out a sudden drop-dead)
   drop1 (added horizontal to avoid runaway)

It is not costly to use an envelope that "goes on" longer than needed

> makeDevEnvForZone      :: PreZone → EnvType → Maybe DevEnv
> makeDevEnvForZone pz envType             =
>   Just $ makeDevEnv
>     envType
>     (toSustainLevel wSustainL envType)
>     (fromTimecents wDelay)
>     (fromTimecents wAttack)
>     (fromTimecents wHold)
>     (fromTimecents wDecay)
>     (fromTimecents wRelease)
>   where
>     z                                    = pz.pzSFZone
>
>     wDelay, wAttack, wHold, wDecay, wSustainL, wRelease
>                        :: Maybe Int
>     (wDelay, wAttack, wHold, wDecay, wSustainL, wRelease)
>                                          =
>       if envType == VolumeEnv
>         then (z.zDelayVolEnv, z.zAttackVolEnv, z.zHoldVolEnv, z.zDecayVolEnv, z.zSustainVolEnv, z.zReleaseVolEnv)
>         else (z.zDelayModEnv, z.zAttackModEnv, z.zHoldModEnv, z.zDecayModEnv, z.zSustainModEnv, z.zReleaseModEnv)
>
> makeDevEnv             :: EnvType → Double → Double → Double → Double → Double → Double → DevEnv
> makeDevEnv envType wSustainL wDelay wAttack wHold wDecayScale wReleaseScale
>                                          = deBase
>   where
>     fName                                = "makeDevEnv"
>
>     apply de fun                         = fun de
>
>     deBase                               =
>       foldl'
>         apply
>         (initDevEnv envType)
>         [  initSusLevel
>          , initFixed
>          , initDecayers]
>
>     initSusLevel deIn                    =
>       profess
>         (wSustainL == clip (0, 1) wSustainL)
>         (T.unwords [fName, "Sustain level must be between zero and one, but we encountered", T.show wSustainL])
>         (deIn & (deSusLevel .~ wSustainL))
>     initFixed deIn                       = deIn & (deFixed . fdDelay .~ wDelay)
>                                                 . (deFixed . fdAttack .~ wAttack)
>                                                 . (deFixed . fdHold .~ wHold)
>     initDecayers deIn                    = deIn & (deDecayers . dsDecay . dyParam .~ wDecayScale)
>                                                 . (deDecayers . dsRelease . dyParam .~ wReleaseScale)

Get a DevEnv into the form cached in ResolvePreZone, not yet influenced by keyUpT

> prepareDevEnv           :: DevEnv → Maybe DevEnv
> prepareDevEnv de                         = Just $ prepare de
>   where
>     apply de fun                         = fun de
>
>     prepare             :: DevEnv → DevEnv
>     prepare deFold                        =
>       foldl'
>         apply
>         deFold
>         [  fixDecayerDeltas
>          , proposeVertices]
>
>     fixDecayerDeltas de                  =
>       let
>         fSusLevel                        = de ^. deSusLevel
>         fixDecay dyIn                    = dyIn & (dyDelta .~ safeMul (dyIn ^. dyParam) (1 - fSusLevel))
>         fixRelease dyIn                  = dyIn & (dyDelta .~ safeMul (dyIn ^. dyParam) fSusLevel)
>
>         safeMul a b                      = max minDeltaT (a * b)
>       in
>         de & (deDecayers . dsDecay   %~ fixDecay)
>            . (deDecayers . dsRelease %~ fixRelease)

The result of proposeVertices is stored in DevEnv's parent, the cached Recon. Producing the functional envelope
for every note starts there, with the new input of keyUpT's value.

After retrieving cached Recon, apply keyUpT to its Vol and Mod DevEnvs.

> proposeVertices        :: DevEnv → DevEnv
> proposeVertices de                       = de & (deVertices .~ vxs)
>   where
>     vxs                                  = snd $ foldl' derive (0, []) segInit
>
>     derive (onset, dvs) (which, connex, a0, deltaT, a1)
>                                          =
>       let
>         newDV                            = DevVertex which connex onset deltaT a0 a1
>       in
>         (onset + deltaT, newDV : dvs)
>
>     --    which          connex      ampStart          deltaT           ampEnd
>     segInit                              =
>       [  ("delay",        Stack,         0,             delay,            0)
>        , ("attack",       Stack,         0,             attack,           1)
>        , ("hold",         Stack,         1,             hold,             1)
>        , ("decay",        Stack,         1,             decay,            fSusL)
>        , ("sustain",      Inferred,      fSusL,         fSusT,            fSusL)]
>       where
>         delay                            = de ^. (deFixed . fdDelay)
>         attack                           = de ^. (deFixed . fdAttack)
>         hold                             = de ^. (deFixed . fdHold)
>         decay                            = de ^. (deDecayers . dsDecay . dyDelta)
>         fSusL                            = de ^. deSusLevel
>         fSusT                            = minUseful

First, cut vertex list at keyUpT.  This cut will fall during conceptually-infinite-at-that-point sustain phase, or
earlier. When playing, we want note to immediately commence the release phase, decaying at the specified rate. 

After establishing a drop-dead time (dropT), we use that to - again - cut vertex list. The end-effect is to
immediately enter drop0 phase that ENDS on dropT. Yes, dropT could be earlier than keyUpT.

> layoutDevEnv           :: SynthSwitches → Double → DevEnv → Maybe DevEnv
> layoutDevEnv _ keyUpT
>   | traceIf trace_LDE False              = undefined
>   | otherwise                            = Just . layout
>   where
>     fName                                = "layoutDevEnv"
>     trace_LDE                            = T.unwords [fName, "keyUpT=" <> T.show keyUpT]
>
>     apply de fun                         = fun de
>
>     layout             :: DevEnv → DevEnv
>     layout deFold                        =
>       foldl'
>         apply
>         deFold
>         [  storeKeyUpT
>          , storeSustainT
>          , slipItIn
>          , cutAtKeyUp
>          , calculateDrop]
>
>     storeKeyUpT de                       = de & (deKeyUpT .~ keyUpT)
>     storeSustainT de                     = de & (deSustainT .~ max minDeltaT (keyUpT - getFixedTotal de))
>     getFixedTotal de                     =     de ^. deFixed . fdDelay
>                                              + de ^. deFixed . fdAttack
>                                              + de ^. deFixed . fdHold
>                                              + de ^. deDecayers . dsDecay . dyDelta
>     slipItIn de                          =
>       let
>         setSustainT    :: DevEnv → [DevVertex] → DevVertex → [DevVertex]
>         setSustainT de dvs dv            =
>           if (dv ^. dvConnex) == Inferred
>             then (dv & (dvDeltaT .~ (de ^. deSustainT))) : dvs
>             else dv : dvs
>         newVerts                         = foldl' (setSustainT de) [] (de ^. deVertices)
>       in
>         de & (deVertices .~ newVerts)
>     cutAtKeyUp de                        = cutVertices CutSoft (de ^. deKeyUpT) de
>     calculateDrop de                     =
>       let
>         myDrop                           = foldl' addUp 0 (de ^. deVertices)
>         addUp soFar dv                   = soFar + getElapsed dv
>         getElapsed dv                    = max minDeltaT (extract x t)
>           where
>             x                            = dv ^. dvConnex
>             t                            = dv ^. dvDeltaT
>             extract Stack tIn            = tIn
>             extract Inferred tIn         = tIn
>             extract Fluff _              = 0
>       in
>         de & (deDropT .~ myDrop)
>
> broadcastStep          :: (DevEnv → Maybe DevEnv) → EnvBank → EnvBank
> broadcastStep stepFun envBank            =
>   let
>     step de                              = de >>= stepFun
>   in
>     envBank & ((ebLeft  . _1) %~ step)
>             . ((ebLeft  . _2) %~ step)
>             . ((ebRight . _1) %~ step)
>             . ((ebRight . _2) %~ step)

Receive final value of dropT. Where existing, each envelope will be further developed: cut vertices (again)
and map DevVertex's into Segments.

> emitDevEnv             :: SynthSwitches → Double → DevEnv → Maybe DevEnv
> emitDevEnv sw !dropT de                  = Just $ emit de
>   where
>     apply de fun                         = fun de
>
>     emit               :: DevEnv → DevEnv
>     emit deFold                          =
>       foldl'
>         apply
>         deFold
>         [  storeDropT
>          , cutAtDrop
>          , proposeSegments]
>
>     storeDropT de                        = de & (deDropT .~ dropT)
>     cutAtDrop de                         =
>       let
>         !gap                             = de ^. deDropT - de ^. deKeyUpT
>         !undrop                          = max minDeltaT (gap * fromRational sw.dropFraction)
>       in
>         cutVertices CutHard (de ^. deDropT - undrop) de
>     proposeSegments de
>       | traceIf trace_PS False           = undefined
>       | otherwise                        = de & (deSegments .~ Segments (0 : amps) deltaTs)
>       where
>         fName                            = "proposeSegments"
>         trace_PS                         = T.unwords [fName, showVXs (de ^. deVertices)]
>
>         dvxs                             = de ^. deVertices
>         (amps, deltaTs)                  = (map _dvAmp1 dvxs, map _dvDeltaT dvxs)
>
> cutVertices            :: DevCutType → Double → DevEnv → DevEnv
> cutVertices cutType cutT de
>   | traceIf trace_CV False               = undefined
>   | otherwise                            = de & (deVertices .~ (vxs ++ added))
>   where
>     fName                                = "cutVertices"
>     trace_CV                             = T.unwords [fName, T.show (cutType, cutT, length vxsCut)]

Since cutT > 0 and first onset is 0, we are guaranteed to have at least one vertex in vxsCut. (First vertex
being Fluff is illegal, though we do not check that here.)

>     vxsCut                               = takeWhile pass (de ^. deVertices)
>                                              where pass vx = (vx ^. dvOnsetT) < cutT && (vx ^. dvConnex) /= Fluff
>     (cinit, clast)                       = deJust fName (unsnoc vxsCut)
>     vxs                                  = snoc cinit (interp clast)
>
>     interp             :: DevVertex → DevVertex
>     interp dv                            =
>       let
>         dT                               = dv ^. dvDeltaT
>         dT'                              = max minDeltaT (cutT - (dv ^. dvOnsetT))
>         ratio                            = dT' / dT
>         dA                               = (dv ^. dvAmp1) - (dv ^. dvAmp0)
>         newA                             = (dv ^. dvAmp0) + (ratio * dA)
>       in
>         dv & (dvDeltaT .~ dT')
>            . (dvAmp1 .~ newA)
>
>     vertLast                             = last vxs
>     ampLast                              = vertLast ^. dvAmp1
>     onset                                = vertLast ^. dvOnsetT + vertLast ^. dvDeltaT
>     added                                =
>       if cutType == CutSoft
>         then [  DevVertex "release" Stack onset release ampLast 0 ]
>         else [  DevVertex "drop0" Fluff onset minUseful ampLast 0
>               , DevVertex "drop1" Fluff (onset + minUseful) 1 0 0 ]
>     release                              = de ^. (deDecayers . dsRelease . dyDelta)

Exploit symmetry of: L and R, volumeEnv and modulationEnv =============================================================
The four "arms" each can be Nothing or Just DevEnv. "Layout" the Just ones, "emit" those and apply back to
reconL and/or reconR

> bankDevEnvs            :: SynthSwitches → Double → Double → Bool → (Recon, Maybe Recon)
>                           → (Double, EnvBank)
> bankDevEnvs sw !keyUpT !secsSampled !looping (reconL, mreconR)
>                                          = (dropT, envBank')
>   where
>     envBank_                             =
>       EnvBank 
>         (reconL ^. rVolAndModEnv)
>         (maybe (Nothing, Nothing) _rVolAndModEnv mreconR)
>
>     envBank                              = broadcastStep (layoutDevEnv sw keyUpT) envBank_
>
>     !dropT                               = if looping then maximum allDrops else secsSampled
>       where
>         allDrops                         = [  keyUpT
>                                             , maybe 0 _deDropT (envBank ^. (ebLeft . _1))
>                                             , maybe 0 _deDropT (envBank ^. (ebLeft . _2))
>                                             , maybe 0 _deDropT (envBank ^. (ebRight . _1))
>                                             , maybe 0 _deDropT (envBank ^. (ebRight . _2)) ]
>
>     envBank'                             = broadcastStep (emitDevEnv sw dropT) envBank

These are the possible configurations of EnvBank: =====================================================================

EnvBank (True,True) (True,True)            = stereo, yes modulation env
EnvBank (True,False) (True,False)          = stereo, no modulation env
EnvBank (True,True) (False,False)          = mono, yes modulation env
EnvBank (True,False) (False,False)         = mono, no modulation env

> applyEnvBank           :: EnvBank → (Recon, Maybe Recon) → (Recon, Maybe Recon)
> applyEnvBank envBank (reconL, mreconR)
>   | traceIf trace_AA False               = undefined
>   | otherwise                            = (reconL', mreconR')
>   where
>     fName                                = "applyEnvBank"
>     trace_AA                             = T.unwords [fName, T.show (BF.bimap isJust isJust (envBank ^. ebLeft))
>                                                            , T.show (BF.bimap isJust isJust (envBank ^. ebRight))]  
>
>     reconL'                              = reconL & rVolAndModEnv .~ (envBank ^. ebLeft)
>     mreconR'                             =
>       let
>         assign reconR                    = Just (reconR & rVolAndModEnv .~ (envBank ^. ebRight))
>       in
>         mreconR >>= assign
  
Discrete envelope checking ============================================================================================

We use the envelope's signal to fill up a bucket, which is then checked for violations.

> discretizeEnvelope     :: Double → Double → Segments → DiscreteSig Double
> discretizeEnvelope clockRate targetT segs    =
>   if howMany < 5 && howNegative > -0.2
>     then dsig
>     else invokeError
>            $ T.unwords [fName, "too many negative values - cause may be runaway"
>            , T.show (howMany, howNegative)]
>   where
>     fName                                = "discretizeEnvelope"
>
>     dsig
>       | slwR                             = deJust fName $ fromSignal fName (targetT + minUseful) ssignal
>       | ctrR                             = deJust fName $ fromSignal fName (targetT + minUseful) csignal
>       | audR                             = deJust fName $ fromSignal fName (targetT + minUseful) asignal
>       | otherwise                        = invokeError $ T.unwords [fName, T.show clockRate, "clockRate not supported"]
>
>     nindices                             = VU.findIndices (< 0) dsig.dsigVec
>     nvalues                              = VU.map (dsig.dsigVec VU.!) nindices
>     howMany                              = VU.length nindices
>     howNegative                          = VU.sum nvalues
>
>     ssignal            :: SlwSF () Double
>     ssignal                              =
>       proc () → do
>         slw ← envLineSeg (segs ^. sAmps) (segs ^. sDeltaTs)                  ⤙ ()
>         outA ⤙ slw
>
>     csignal            :: CtrSF () Double
>     csignal                              =
>       proc () → do
>         ctr ← envLineSeg (segs ^. sAmps) (segs ^. sDeltaTs)                  ⤙ ()
>         outA ⤙ ctr
>
>     asignal            :: AudSF () Double
>     asignal                              =
>       proc () → do
>         aud ← envLineSeg (segs ^. sAmps) (segs ^. sDeltaTs)                  ⤙ ()
>         outA ⤙ aud
>
>     slwR, ctrR, audR   :: Bool
>     slwR                                 = abs (clockRate - slwRate) < epsilon
>     ctrR                                 = abs (clockRate - ctrRate) < epsilon
>     audR                                 = abs (clockRate - audRate) < epsilon
>       
> envAsDiscreteSig       :: Double → DevEnv → Maybe (DiscreteSig Double)
> envAsDiscreteSig clockRate de
>   | noisy prolog                         = invokeError $ T.unwords [fName, "non-zero prolog", T.show prolog]
>   | noisy epilog                         = invokeError $ T.unwords [fName, "non-zero epilog", T.show epilog]
>   | (VolumeEnv == (de ^. deEnvType)) && dipix < (kSig' `div` 10)
>                                          =
>     invokeError $ T.unwords [fName, "under", T.show dipThresh, "at", T.show dipix, "of", T.show (kSig, kVec)]
>   | otherwise                            = Just dsig
>   where
>     fName                                = "envAsDiscreteSig"
>
>     segs                                 = de ^. deSegments
>     allTime                              = sum (segs ^. sDeltaTs)
>     dsig                                 = discretizeEnvelope clockRate allTime segs
>
>     noisy             :: VU.Vector Double → Bool
>     noisy air                            = VU.foldr ((+) . abs) 0 air > epsilon
>
>     dipThresh          :: Double         = 1/10
>
>     kVec, kSig, kSig'  :: Int
>     kVec                                 = VU.length dsig.dsigVec
>     kSig                                 = truncate $ clockRate * allTime
>     kSig'                                = truncate $ clockRate * min allTime 0.5
>     kSkip                                = round    $ clockRate * (de ^. (deFixed . fdDelay) + (de ^. (deFixed . fdAttack) ) )
>     kCheck                               = truncate $ clockRate * 0.75 * minDeltaT
>
>     prolog, afterAttack
>                         :: VU.Vector Double
>     prolog                               = VU.slice 0               kCheck           dsig.dsigVec
>     epilog                               = VU.slice kSig            kCheck           dsig.dsigVec
>     afterAttack                          = VU.slice kSkip           (kSig - kSkip)   dsig.dsigVec
>     dipix                                = kSkip + fromMaybe kSig (VU.findIndex (< dipThresh) afterAttack)
>
> analyzeDevEnv          :: DevEnv → Text
> analyzeDevEnv de       =
>   T.unwords
>     [ (if de ^. deEnvType == VolumeEnv then "Vol" else "Mod") <> " DevEnv analysis:\n"
>     , "keyUpT="     <> T.show (de ^. deKeyUpT)
>     , "dropT="      <> T.show (de ^. deDropT)
>     , "verts="      <> T.show (length $ de ^. deSegments . sDeltaTs)
>     , "amps="       <> T.show (length (de ^. deSegments . sAmps))     <> "\n"
>     , "fixed="      <> T.show (de ^. deFixed)                         <> "\n"
>     , "decayers="   <> T.show (de ^. deDecayers)                      <> "\n"
>     , T.concat $ map dumpEach (de ^. deVertices)]
>     where
>       dumpEach dv                      = T.unwords [T.show dv, "\n"]

The End