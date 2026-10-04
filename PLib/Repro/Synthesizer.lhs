> {-# LANGUAGE Arrows #-}
> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE UnicodeSyntax #-}

Synthesizer
William Clements
May 14, 2023

> module PLib.Repro.Synthesizer ( eutSynthesize, vetAsDiscreteSig ) where
>
> import Control.Arrow
> import Control.Arrow.Operations ( ArrowCircuit(delay) )
> import Control.Lens hiding ( element )
> import Data.Array.Unboxed
> import qualified Data.Audio              as A
> import Data.Int ( Int16, Int32 )
> import Data.List
> import Data.Maybe
> import Data.Text ( Text )
> import qualified Data.Text               as T
> import qualified Data.Vector.Strict      as VB
> import qualified Data.Vector.Unboxed     as VU
> import Euterpea.IO.Audio.Basics ( outA, apToHz )
> import Euterpea.IO.Audio.BasicSigFuns
> import Euterpea.IO.Audio.Types
> import Euterpea.Music ( Dur, AbsPitch )
> import PLib.Debug
> import PLib.Music.Siren
> import PLib.Repro.Discrete
> import PLib.Repro.DiscreteWork
> import PLib.Repro.Envelopes
> import PLib.Repro.EnvelopesWork
> import PLib.Repro.Modulation
> import PLib.Repro.Zone
> import PLib.SoundFont.Directives
> import PLib.SoundFont.SFSpec
> import PLib.SoundFont.Utility
  
Signal function-based synth ===========================================================================================

Each Midi note, fully specified, comes here to be synthesized.

> eutSynthesize          :: ∀ p . Clock p ⇒
>                           SynthSwitches
>                           → (Recon, Maybe Recon)
>                           → NoteOn
>                           → VB.Vector Double
>                           → Double
>                           → Dur
>                           → SampleArrays
>                           → (Double, Signal p () (Double, Double))
> eutSynthesize sw (reconL, mreconR) noon sweeps sr dur samplea
>   | traceIf trace_ES False               = undefined
>   | otherwise                            =
>   if isNothing mreconR
>     then (revisedDur, eutSplit <<< pumpMono)
>     else (revisedDur, pumpStereo)
>   where
>     fName              :: Text           = "eutSynthesize"
>     trace_ES                             =
>       T.unwords [fName, "numPoints",  T.show num
>                       , "freqRatio",  T.show freqRatio
>                       , "sr",         T.show sr
>                       , "deltaCalc",  T.show deltaCalc] 
>
>     revisedDur          :: Double        = fromRational dur
>
>     reconR                               = fromJust mreconR
>     (m8nL, m8nR)                         = (reconL.rM8n, reconR.rM8n)
>
>     num, tSampled, tScored
>                        :: Double
>     num                                  = fromIntegral (reconL.rApplied.rEnd - reconL.rApplied.rStart)
>     tSampled                             = num * freqRatio / sr
>     tScored                              = 1 * fromRational dur
>
>     looping            :: Bool           = tScored > tSampled
>                                            && (reconL.rSampleMode /= A.NoLoop)
>                                            && sw.useLoopSwitching
>     secsToPlay         :: Double         = if looping
>                                              then tScored
>                                              else min tSampled tScored
>     tf                                   =
>       TimeFrame
>         tSampled
>         tScored
>         secsToPlay
>         looping
>
>     freqRatio, rateRatio, freqFactor, deltaCalc
>                        :: Double
>     freqRatio                            =
>       case reconL.rTuning of
>         0                                → 1
>         100                              → apToHz reconL.rRootKey / apToHz noon.noteOnKey
>         _                                → microtoneRatio (reconL.rRootKey - noon.noteOnKey) reconL.rTuning
>     rateRatio                            = rate (undefined::p) / sr
>     freqFactor                           = freqRatio * rateRatio / fromMaybe 1 reconL.rPitchCorrection
>     deltaCalc                            = 1 / (num * freqFactor)
>
>     pumpMono           :: Signal p () Double
>     eutSplit           :: Signal p Double (Double, Double)
>     pumpStereo         :: Signal p () (Double, Double)
>     modulateStereo, ampStereo
>                        :: Signal p (Double, Double) (Double, Double)
>     eutDriver          :: Signal p () Double
>     pumpMonoSample     :: Signal p Double Double
>     pumpStereoSample   :: Signal p Double (Double, Double)
>
>     pumpMono                             =
>       eutDriver
>         >>> pumpMonoSample
>         >>> eutModulate         sw tf m8nL noon
>         >>> eutEffectsMono      sw (deJust fName reconL.rEffects)
>         >>> eutAmplify          sw tf reconL.rM8n reconL.rVolEnv sweeps noon
>
>     pumpStereo                           = 
>       eutDriver
>         >>> pumpStereoSample
>         >>> modulateStereo
>         >>> eutEffectsStereo    sw (deJust fName reconL.rEffects) (deJust fName reconR.rEffects)
>         >>> ampStereo 
>     {-# SCC pumpStereo #-}
>
>     eutSplit                             =
>       proc sIn → do
>         outA                             ⤙ (sIn, sIn)
>
>     eutDriver                            = if tf ^. tfLooping
>                                              then procDriver calcLooping
>                                              else procDriver calcNotLooping
>       where
>         lst, len       :: Double
>         (lst, len)                       = normalizeLooping reconL
>
>         calcLooping, calcNotLooping
>                        :: Double → Double
>         calcLooping next                 = if next > len    then lst                      else next
>         calcNotLooping next              = if next > 1      then frac next                else next
>                                              where frac = snd . properFraction
>
>         procDriver calcPhase             = proc () → do
>           modSig                         ← eutModSignals sw tf reconL.rM8n ToPitch     ⤙ ()
>           let delta                      =
>                 deltaCalc * evaluateModSignals "procDriver" reconL.rM8n ToPitch noon modSig
>           rec
>             let phase                    = calcPhase next
>             next           ← delay 0     ⤙ phase + delta                           
>           outA                           ⤙ phase
>     {-# SCC eutDriver #-}
>
>     modulateStereo                       =
>       proc (sL, sR) → do
>         mL                               ← eutModulate sw tf m8nL noon                 ⤙ sL
>         mR                               ← eutModulate sw tf m8nR noon                 ⤙ sR
>         outA                                                                           ⤙ (mL, mR)
>     {-# SCC modulateStereo #-}
>
>     ampStereo                            =
>       proc (tL, tR) → do
>         mL                               ← eutAmplify sw tf reconL.rM8n reconL.rVolEnv sweeps noon
>                                                                                        ⤙ tL
>         mR                               ← eutAmplify sw tf reconR.rM8n reconR.rVolEnv sweeps noon
>                                                                                        ⤙ tR
>         outA                                                                           ⤙ (mL, mR)
>     {-# SCC ampStereo #-}
>
>     pumpMonoSample                       =
>       proc pos                           → do
>         let pos'       :: Double         = fromIntegral (a.rEnd - a.rStart) * pos
>         let ix         :: Int            = truncate pos'
>         let offset     :: Double         = pos' - fromIntegral ix
>
>         let a1L                          = samplePointInterp offset (fromIntegral a.rStart + ix)
>         outA                             ⤙ a1L * ampL
>       where
>         a                                = reconL.rApplied
>         cAttenL        :: Double         =
>           fromCentibels (reconL.rAttenuation + evaluateMods ToInitAtten reconL.rM8n.mModsMap noon)
>         ampL                             = fromIntegral noon.noteOnVel / 100 / cAttenL
>     {-# SCC pumpMonoSample #-}
>
>     pumpStereoSample                     =
>       proc pos                           → do
>         let pos'       :: Double         = fromIntegral (appliedL.rEnd - appliedL.rStart) * pos
>         let ix         :: Int            = truncate pos'
>         let offset     :: Double         = pos' - fromIntegral ix
>
>         let a1L        :: Double         = samplePointInterp offset (appliedL.rStart + ix) 
>         let a1R        :: Double         = samplePointInterp offset (appliedR.rStart + ix)
>         outA                             ⤙ (a1L * ampL, a1R * ampR)
>       where
>         Recon{rAttenuation = attenL, rApplied = appliedL}
>                                          = reconL
>         Recon{rAttenuation = attenR, rApplied = appliedR}
>                                          = reconR
>         Modulation{mModsMap = mmodsL}    = m8nL
>         Modulation{mModsMap = mmodsR}    = m8nR
>         cAttenL                          = fromCentibels (attenL + evaluateMods ToInitAtten mmodsL noon)
>         cAttenR                          = fromCentibels (attenR + evaluateMods ToInitAtten mmodsR noon)
>         ampL                             = fromIntegral noon.noteOnVel / 100 / cAttenL
>         ampR                             = fromIntegral noon.noteOnVel / 100 / cAttenR
>     {-# SCC pumpStereoSample #-}

Returns sample point as (normalized) Double

>     {-# INLINE samplePoint #-}
>     samplePoint        :: Int → Double
>     samplePoint ix                       = maybe (A.toSample n16) (const $ A.toSample n32) samplea.ssM24
>       where
>         n16            :: Int16          = samplea.ssData ! ix
>         n32            :: Int32          = fromIntegral n16 * 2 ^ 16 + fromIntegral (fromJust samplea.ssM24 ! ix)
>     {-# SCC samplePoint #-}
>
>     {-# INLINE samplePointInterp #-}
>     samplePointInterp  :: Double → Int → Double
>     samplePointInterp offs ix            = s0 + offs * (s1 - s0)
>       where
>         s0, s1         :: Double
>         (s0, s1)                         = (samplePoint ix, samplePoint (ix + 1))
>     {-# SCC samplePointInterp #-}

Microtones ============================================================================================================

Account for custom frequency intervals = SoundFont scale tuning : 0 < x < 100 < 1200
In this path to non-12-tones-to-the-octave music, multiple root pitches are incompatible.
So handle the current note's pitch only.

For example, input of 3 = key interval, 50 = scale tuning, yields ratio of: 1.09
Multiply the root frequency by that to give output frequency

> microtoneRatio         :: AbsPitch → Int → Double
> microtoneRatio apDelta tuning            = pow 2 (fromIntegral (apDelta * tuning) / 1_200)

Resonance =============================================================================================================

> addResonance           :: ∀ p . Clock p ⇒ Modulation → NoteOn
>                           → Signal p (Double, ModSignals) Double
> addResonance m8n noon                    =
>   proc (sIn, msig)                       → do
>     let fc                               = modulateFc msig
>     pickled ← procFilter m8n.mLowpass    ⤙ (sIn, fc)
>     outA                                 ⤙ pickled
>   where
>     modulateFc         :: ModSignals → Double
>     modulateFc msig                      =
>       clip freakRange (lowpassFc m8n.mLowpass * evaluateModSignals "modulateFc" m8n ToFilterFc noon msig)

Modulation Signals ====================================================================================================

> eutModSignals          :: ∀ p . Clock p ⇒ SynthSwitches → TimeFrame → Modulation → ModDestType
>                           → Signal p () ModSignals
> eutModSignals sw tf m8n md            =
>   proc _                                 → do
>     aL1 ← doEnvelope  sw tf kModEnvL                 ⤙ ()
>     aL2 ← doLFO       kModLfoL                       ⤙ ()
>     aL3 ← doLFO       kVibLfoL                       ⤙ ()
>     outA                                             ⤙ ModSignals aL1 aL2 aL3
>   where
>     kModEnvL           :: Maybe FEnvelope
>     kModLfoL, kVibLfoL :: Maybe LFO
>     (kModEnvL, kModLfoL, kVibLfoL)       = case md of
>       ToPitch                            → ( m8n.mModEnv, m8n.mModLfo, m8n.mVibLfo)
>       ToFilterFc                         → ( m8n.mModEnv, m8n.mModLfo, Nothing)
>       ToVolume                           → ( Nothing,     m8n.mModLfo, Nothing)
>       _                                  →
>         error $ unwords["only ToPitch, ToFilterFc, and ToVolume supported in eutModSignals, not", show md]

Modulation ============================================================================================================

> eutModulate            :: ∀ p . Clock p ⇒ SynthSwitches → TimeFrame → Modulation → NoteOn
>                           → Signal p Double Double
> eutModulate sw tf m8n noon               =
>   proc a1L                               → do
>     modSigL                              ← eutModSignals sw tf m8n ToFilterFc             ⤙ ()
>     a2L                                  ← addResonance m8n noon                          ⤙ (a1L, modSigL)
>     outA                                                                                  ⤙ a2L
>
> doEnvelope             :: ∀ p . Clock p ⇒ SynthSwitches → TimeFrame → Maybe FEnvelope → Signal p () Double
> doEnvelope sw tf                         = maybe (constA 1) makeSF
>   where
>     fName                                = "doEnvelope"
>
>     makeSF             :: FEnvelope → Signal p () Double
>     makeSF envIn                         =
>       let
>         (envNow, segs)                   = proposeSegments tf envIn
>         ok                               = vetEnvelope sw envNow segs
>       in
>         if ok
>           then envLineSeg segs.sAmps segs.sDeltaTs
>           else error $ unwords [fName, "computed envelope rejected", show segs]

Emphasis on vetting ===================================================================================================

Viability of the envelope "proposal" is checked for a few conditions not easily diagnosed when listening to produced
audio. For example, there should always be zeros at the beginning and end of every note envelope.

> maybeVetAsDiscreteSig  :: FEnvelope → Segments → Bool
> maybeVetAsDiscreteSig env segs           = (dt /= clip (1/32, 2) dt) || isJust (vetAsDiscreteSig ctrRate env segs)
>   where
>     dt                                   = maybe minDeltaT _eeTargetT (env ^. fExtras)
>
> vetAsDiscreteSig       :: Double → FEnvelope → Segments → Maybe (DiscreteSig Double)
> vetAsDiscreteSig clockRate env segs
>   | noisy prolog                         = error "non-zero prolog"
>   | noisy epilog                         = error "non-zero epilog"
>   | isNothing (env ^. fModTriple) && dipix < (kSig' `div` 5)
>                                          =
>     error $ T.unpack $ T.unwords [fName, "under", T.show dipThresh, "at", T.show dipix, "of", T.show (kSig, kVec)]
>   | otherwise                            = Just dsig
>   where
>     fName                                = "vetAsDiscreteSig"
>
>     targetT                              = deJust fName (env ^. fExtras) ^. eeTargetT
>     dsig                                 = discretizeEnvelope clockRate targetT segs
>
>     noisy             :: VU.Vector Double → Bool
>     noisy air                            = VU.foldr ((+) . abs) 0 air > epsilon
>
>     dipThresh          :: Double         = 1/10
>
>     kVec, kSig, kSig'  :: Int
>     kVec                                 = VU.length dsig.dsigVec
>     kSig                                 = truncate $ clockRate * targetT
>     kSig'                                = truncate $ clockRate * min targetT 0.5
>     kSkip                                = round    $ clockRate * ((env ^. fDelayT) + (env ^. fAttackT))
>     kCheck                               = truncate $ clockRate * 0.75 * minDeltaT
>
>     prolog, epilog, afterAttack
>                         :: VU.Vector Double
>     prolog                               = VU.slice 0               kCheck dsig.dsigVec
>     epilog                               = VU.slice (kSig - kCheck) kCheck dsig.dsigVec
>     afterAttack                          = VU.slice kSkip (kSig - kSkip)   dsig.dsigVec
>     dipix                                = kSkip + fromMaybe kSig (VU.findIndex (< dipThresh) afterAttack)
  
Discrete envelope checking ============================================================================================

We realize/discretize the envelope's signal. The resulting block is checked for violations.

> discretizeEnvelope     :: Double → Double → Segments → DiscreteSig Double
> discretizeEnvelope clockRate targetT segs    =
>   if howMany < 5 && howNegative > -0.2
>     then dsig
>     else error "too many negative values"
>   where
>     fName              :: Text           = "discretizeEnvelope"
>
>     dsig
>       | slwR                             = deJust fName $ fromSignal fName (targetT + minUseful) ssignal
>       | ctrR                             = deJust fName $ fromSignal fName (targetT + minUseful) csignal
>       | audR                             = deJust fName $ fromSignal fName (targetT + minUseful) asignal
>       | otherwise                        = error $ T.unpack $ T.unwords [fName, T.show clockRate, "clockRate not supported"]
>
>     nindices                             = VU.findIndices (< 0) dsig.dsigVec
>     nvalues                              = VU.map (dsig.dsigVec VU.!) nindices
>     howMany                              = VU.length nindices
>     howNegative                          = VU.sum nvalues
>
>     ssignal            :: SlwSF () Double
>     ssignal                              =
>       proc () → do
>         slw ← envLineSeg segs.sAmps segs.sDeltaTs ⤙ ()
>         outA ⤙ slw
>
>     csignal            :: CtrSF () Double
>     csignal                              =
>       proc () → do
>         ctr ← envLineSeg segs.sAmps segs.sDeltaTs ⤙ ()
>         outA ⤙ ctr
>
>     asignal            :: AudSF () Double
>     asignal                              =
>       proc () → do
>         aud ← envLineSeg segs.sAmps segs.sDeltaTs ⤙ ()
>         outA ⤙ aud
>
>     slwR, ctrR, audR   :: Bool
>     slwR                                 = abs (clockRate - slwRate) < epsilon
>     ctrR                                 = abs (clockRate - ctrRate) < epsilon
>     audR                                 = abs (clockRate - audRate) < epsilon
>       
> vetEnvelope            :: SynthSwitches → FEnvelope → Segments → Bool
> vetEnvelope sw env segs
>   | badAmp || badDeltaT                  = error $ T.unpack $ T.unwords [fName, "negative amp or deltaT", T.show segs]
>   | abs (a - b) > 0.01 || abs (b - c) > 0.01
>                                          = error $ T.unpack $ T.unwords [fName, "doesn't add up", T.show (a, b, c)]
>   | not sw.vetEnvelopes                  = True
>   | otherwise                            = maybeVetAsDiscreteSig env segs
>   where
>     fName                                = "vetEnvelope"
>
>     ee                                   = deJust fName (env ^. fExtras)

Negative values fatal for amps or deltaTs

>     badAmp, badDeltaT  :: Bool
>     badAmp                               = isJust $ find (< 0) segs.sAmps
>     badDeltaT                            = isJust $ find (< 0) segs.sDeltaTs

Three different ways of computing the envelope duration must all get same answer (within 1/100 seconds)

>     a, b, c            :: Double
>     a                                    = feSum env
>     b                                    = ee ^. eeTargetT
>     c                                    = foldl' (+) (ee ^. eePostT - 1) segs.sDeltaTs

Amplification =========================================================================================================

> eutAmplify             :: ∀ p . Clock p ⇒
>                           SynthSwitches → TimeFrame → Modulation
>                           → Maybe FEnvelope → VB.Vector Double
>                           → NoteOn → Signal p Double Double
> eutAmplify sw tf m8n volEnv sweeps noon  =
>   proc a1L → do
>     aenvL                                ← doEnvelope sw tf volEnv                       ⤙ ()
>     aSweep                               ← doSweepingEnvelope (tf ^. tfSecsToPlay) eor   ⤙ ()
>     modSigL                              ← eutModSignals sw tf m8n ToVolume              ⤙ ()
>     let a2L                              =
>           a1L * aenvL * (aSweep / 100) * evaluateModSignals fName m8n ToVolume noon modSigL
>     outA                                 ⤙ a2L
>   where
>     fName                                = "eutAmplify"
>
>     eor                                  = if VB.null sweeps
>                                              then Left noon.noteOnVel
>                                              else Right sweeps

Effects ===============================================================================================================

> eutEffectsMono       :: ∀ p . Clock p ⇒ SynthSwitches → Effects → Signal p Double Double
> eutEffectsMono sw ef                     =
>   proc aL → do
>     chL ← eutChorus sw.chorusRate sw.chorusDepth ef.efChorus
>                                                          ⤙ aL
>     rbL ← eutReverb ef.efReverb                          ⤙ aL
>
>     let mixL = (  ef.efChorus       * chL
>                 + ef.efReverb       * rbL
>                 + (1 - ef.efChorus) * aL
>                 + (1 - ef.efReverb) * aL) / 2
>
>     let pL                                               =
>           if sw.noStereoNoPan then mixL else fst $ doPan (ef.efPan, ef.efPan) (mixL, mixL)
>
>     pL' ←          if not sw.useDCBlock
>                      then delay 0                        ⤙ pL
>                      else dcBlock dcBlockCharacteristic  ⤙ pL
>     outA                                                 ⤙ pL'
>
> eutEffectsStereo       :: ∀ p . Clock p ⇒
>                           SynthSwitches → Effects → Effects → Signal p (Double, Double) (Double, Double)
> eutEffectsStereo sw effL effR            =
>   proc (aL, aR)                          → do
>     chL ← eutChorus sw.chorusRate sw.chorusDepth cFactorL
>                                                          ⤙ aL
>     chR ← eutChorus sw.chorusRate sw.chorusDepth cFactorR
>                                                          ⤙ aR
>
>     rbL ← eutReverb rFactorL                             ⤙ aL
>     rbR ← eutReverb rFactorR                             ⤙ aR
>
>     let mixL                             =
>                (  cFactorL       * chL
>                 + rFactorL       * rbL
>                 + (1 - cFactorL) * aL
>                 + (1 - rFactorL) * aL) / 2
>     let mixR                             =
>                (  cFactorR       * chR
>                 + rFactorR       * rbR
>                 + (1 - cFactorR) * aR
>                 + (1 - rFactorR) * aR) / 2
>
>     let (pL, pR) = doPan (pFactorL, pFactorR) (mixL, mixR)
>
>     pL' ←        if not sw.useDCBlock
>                    then delay 0                          ⤙ pL
>                    else dcBlock dcBlockCharacteristic    ⤙ pL
>     pR' ←        if not sw.useDCBlock
>                    then delay 0                          ⤙ pR
>                    else dcBlock dcBlockCharacteristic    ⤙ pR
>     outA                                                 ⤙ (pL', pR')
>   where
>     Effects{efChorus = cFactorL, efReverb = rFactorL, efPan = pFactorL} = effL
>     Effects{efChorus = cFactorR, efReverb = rFactorR, efPan = pFactorR} = effR
> 
> eutChorus              :: ∀ p . Clock p ⇒ Double → Double → Double → Signal p Double Double
> eutChorus crate cdepth cFactor           =
>   if cFactor > 0
>     then makeSF
>     else delay 0                                            
>   where
>     makeSF                               = proc sIn → do
>       z1 ← safeDelayLine1 0.023 0.017    ⤙ sIn
>       z2 ← safeDelayLine1 0.025 0.019    ⤙ sIn
>       z3 ← safeDelayLine1 0.029 0.023    ⤙ sIn
>       let sOut                           = coeff1 * z1 + coeff2 * z2 + coeff3 * z3
>       outA                               ⤙ sOut
>
>     coeff1 = 1/3
>     coeff2 = 1/3
>     coeff3 = 1/3
>
>     safeDelayLine1 maxDel del            =
>       profess
>         (maxDel >= del + cdepth)
>         (T.unwords [  "safeDelayLine1: maxDel"                   , T.show maxDel
>                     , "provided to delayLine1 lacks capacity for", T.show (del + cdepth)])
>         (proc sIn → do
>            cphase ← osc (tableSinesN 4096 [1]) 0
>                                          ⤙ crate
>            sOut ← delayLine1 maxDel      ⤙ (sIn, del + cdepth * cphase)
>            outA                          ⤙ sOut)
>
> eutReverb              :: ∀ p . Clock p ⇒ Double → Signal p Double Double
> eutReverb rFactorL                       =
>   if rFactorL > epsilon
>     then eatFreeVerb $ makeFreeVerb roomSize damp width
>     else constA 0
>   where
>     roomSize                             = 0.75
>     damp                                 = 0.25
>     width                                = 1.0
>   
> doPan                  :: (Double, Double) → (Double, Double) → (Double, Double)
> doPan (azimuthL, azimuthR) (sigL, sigR)  = ((ampLL + ampRL)/2, (ampLR + ampRR)/2)
>   where
>     xL                                   = cos ((azimuthL + 0.5) * pi / 2)
>     xR                                   = cos ((azimuthR + 0.5) * pi / 2)
>     ampLL                                = sigL * xL
>     ampLR                                = sigL * (1 - xL)
>     ampRL                                = sigR * xR
>     ampRR                                = sigR * (1 - xR)
>
> dcBlockCharacteristic                    = 0.995
>
> dcBlock                :: ∀ p . Clock p ⇒ Double → Signal p Double Double
> dcBlock characteristic                   = proc xn → do
>   rec
>     let yn             = xn - xn_l + characteristic * yn_l
>     xn_l               ← delay 0         ⤙ xn
>     yn_l               ← delay 0         ⤙ yn
>   outA ⤙ yn

The End