> {-# LANGUAGE Arrows #-}
> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE UnicodeSyntax #-}

Synthesizer
William Clements
May 14, 2023

> module PLib.Repro.Synthesizer ( doSweepingEnvelope, eutBridge, eutSynthesize ) where
>
> import Control.Arrow
> import Control.Arrow.Operations ( ArrowCircuit(delay) )
> import Control.Lens hiding ( element )
> import Data.Array.Unboxed
> import qualified Data.Audio              as A
> import Data.Int ( Int16, Int32 )
> import Data.Maybe
> import Data.Text ( Text )
> import qualified Data.Text               as T
> import qualified Data.Vector.Strict      as VB
> import Euterpea.IO.Audio.Basics ( outA, apToHz )
> import Euterpea.IO.Audio.BasicSigFuns
> import Euterpea.IO.Audio.Types
> import Euterpea.Music ( Dur, AbsPitch )
> import PLib.Debug
> import PLib.Music.Siren
> import PLib.Music.SirenWork
> import PLib.Repro.Modulation
> import PLib.Repro.Zone
> import PLib.Repro.ZoneWork
> import PLib.SoundFont.Directives
> import PLib.SoundFont.SFSpec
> import PLib.SoundFont.Utility
  
Signal function-based synth ===========================================================================================

Each Midi note, fully specified, comes here to be synthesized.

> eutBridge              :: ∀ p . Clock p ⇒
>                           SynthSwitches
>                           → (Recon, Maybe Recon)
>                           → NoteVK
>                           → VB.Vector Double
>                           → Dur
>                           → SampleArrays
>                           → (Double, Signal p () (Double, Double))
> eutBridge sw (reconL, mreconR) notevk sweeps dur samplea
>   | traceIf trace_EB False               = undefined
>   | otherwise                            =
>   (dropT, eutSynthesize sw (reconL', mreconR') notevk sweeps dropT samplea)
>   where
>     fName              :: Text           = "eutBridge"
>     trace_EB                             =
>       T.unwords [fName, "dur="     <>  T.show dur
>                       , "keyUpT="  <>  T.show keyUpT
>                       , "dropT="   <>  T.show dropT]
>
>     keyUpT             :: Double         = fromRational dur
>     (dropT, arms)                        = armDevEnvs keyUpT (reconL, mreconR)
>     (reconL', mreconR')                  = applyArms arms (reconL, mreconR)
>
> eutSynthesize          :: ∀ p . Clock p ⇒
>                           SynthSwitches
>                           → (Recon, Maybe Recon)
>                           → NoteVK
>                           → VB.Vector Double
>                           → Double
>                           → SampleArrays
>                           → Signal p () (Double, Double)
> eutSynthesize sw (reconL, mreconR) notevk sweeps dropTime samplea
>   | traceIf trace_ES False               = undefined
>   | otherwise                            =
>   if isNothing mreconR
>     then eutSplit <<< pumpMono
>     else pumpStereo
>   where
>     fName              :: Text           = "eutSynthesize"
>     trace_ES                             =
>       T.unwords [fName, "numPoints="    <>  T.show numPoints
>                       , "freqRatio="    <>  T.show freqRatio
>                       , "sr="           <>  T.show sr
>                       , "secsSampled="  <>  T.show secsSampled
>                       , "dropTime="     <>  T.show dropTime] 
>
>     reconR                               = fromJust mreconR
>     secsSampled                          = numPoints * freqRatio / sr
>
>     sr                 :: Double         = profess
>                                              (isNothing mreconR || (reconL.rSampleRate == reconR.rSampleRate))
>                                              (T.unwords [fName, "unmatched L and R sample rates", T.show (reconL.rSampleRate, reconR.rSampleRate)])
>                                              reconL.rSampleRate     
>     numPoints          :: Double         = profess
>                                              (isNothing mreconR || (numPointsL == numPointsR))
>                                              (T.unwords [fName, "unmatched L and R sample sizes", T.show (numPointsL, numPointsR)])
>                                              (fromIntegral numPointsL)
>       where
>         numPointsL     :: Int            = reconL.rApplied.rEnd - reconL.rApplied.rStart
>         numPointsR                       = reconR.rApplied.rEnd - reconR.rApplied.rStart
>
>     looping            :: Bool           = dropTime > secsSampled
>                                            && (reconL.rSampleMode /= A.NoLoop)
>                                            && sw.useLoopSwitching
>     tf                                   =
>       TimeFrame
>         (if looping then dropTime else secsSampled)
>         looping
>
>     freqRatio, rateRatio, freqFactor, deltaCalc
>                        :: Double
>     freqRatio                            =
>       case reconL.rTuning of
>         0                                → 1
>         100                              → apToHz reconL.rRootKey / apToHz notevk.vkKey
>         _                                → microtoneRatio (reconL.rRootKey - notevk.vkKey) reconL.rTuning
>     rateRatio                            = rate (undefined::p) / sr
>     freqFactor                           = freqRatio * rateRatio / fromMaybe 1 reconL.rPitchCorrection
>     deltaCalc                            = 1 / (numPoints * freqFactor)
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
>         >>> eutModulate         reconL notevk
>         >>> eutEffectsMono      sw (deJust fName reconL.rEffects)
>         >>> eutAmplify          tf reconL sweeps notevk
>
>     pumpStereo                           =
>       let
>         reconR                           = deJust fName mreconR
>       in
>         eutDriver
>           >>> pumpStereoSample
>           >>> modulateStereo
>           >>> eutEffectsStereo    sw (deJust fName reconL.rEffects) (deJust fName reconR.rEffects)
>           >>> ampStereo 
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
>         calcLooping next                 = if next > len    then lst                   else next
>         calcNotLooping next              = if next > 1      then frac next             else next
>                                              where frac = snd . properFraction
>
>         procDriver calcPhase             = proc () → do
>           modSig                         ← eutModSignals reconL ToPitch                          ⤙ ()
>           let delta                      =
>                 deltaCalc * evaluateModSignals "procDriver" (reconL ^. rM8n) ToPitch notevk modSig
>           rec
>             let phase                    = calcPhase next
>             next                         ← delay 0                                               ⤙ phase + delta                           
>           outA                                                                                   ⤙ phase
>     {-# SCC eutDriver #-}
>
>     modulateStereo                       =
>       let
>         reconR                           = deJust fName mreconR
>       in
>         proc (sL, sR) → do
>           mL                             ← eutModulate reconL notevk                             ⤙ sL
>           mR                             ← eutModulate reconR notevk                             ⤙ sR
>           outA                                                                                   ⤙ (mL, mR)
>     {-# SCC modulateStereo #-}
>
>     ampStereo                            =
>       let
>         reconR                           = deJust fName mreconR
>       in
>         proc (tL, tR) → do
>           mL                             ← eutAmplify tf reconL sweeps notevk                    ⤙ tL
>           mR                             ← eutAmplify tf reconR sweeps notevk                    ⤙ tR
>           outA                                                                                   ⤙ (mL, mR)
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
>           fromCentibels (reconL.rAttenuation + evaluateMods ToInitAtten (reconL ^. rM8n).mModsMap notevk)
>         ampL                             = fromIntegral notevk.vkVel / 100 / cAttenL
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
>         reconR                           = deJust fName mreconR
>         m8nL                             = reconL ^. rM8n
>         m8nR                             = reconR ^. rM8n
>
>         Recon{rAttenuation = attenL, rApplied = appliedL}
>                                          = reconL
>         Recon{rAttenuation = attenR, rApplied = appliedR}
>                                          = reconR
>         Modulation{mModsMap = mmodsL}    = m8nL
>         Modulation{mModsMap = mmodsR}    = m8nR
>         cAttenL                          = fromCentibels (attenL + evaluateMods ToInitAtten mmodsL notevk)
>         cAttenR                          = fromCentibels (attenR + evaluateMods ToInitAtten mmodsR notevk)
>         ampL                             = fromIntegral notevk.vkVel / 100 / cAttenL
>         ampR                             = fromIntegral notevk.vkVel / 100 / cAttenR
>     {-# SCC pumpStereoSample #-}

Returns sample point as (normalized) Double

>     {-# INLINE samplePoint #-}
>     samplePoint        :: Int → Double
>     samplePoint ix                       =
>       profess
>         (ix == clip ibounds ix)
>         (T.unwords ["sample point index", T.show ix, "out of range for", T.show ibounds])
>         (maybe (A.toSample n16) (const $ A.toSample n32) samplea.ssM24)
>       where
>         ibounds        :: (Int, Int)     = bounds samplea.ssData 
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

> addResonance           :: ∀ p . Clock p ⇒ Recon → NoteVK
>                           → Signal p (Double, ModSignals) Double
> addResonance recon notevk                  =
>   proc (sIn, msig)                       → do
>     let fc                               = modulateFc msig
>     pickled                              ← procFilter (recon ^. rM8n).mLowpass                   ⤙ (sIn, fc)
>     outA                                                                                         ⤙ pickled
>   where
>     m8n                :: Modulation     = recon ^. rM8n
>     modulateFc         :: ModSignals → Double
>     modulateFc msig                      =
>       clip freakRange (lowpassFc m8n.mLowpass * evaluateModSignals "modulateFc" m8n ToFilterFc notevk msig)

Modulation Signals ====================================================================================================

> eutModSignals          :: ∀ p . Clock p ⇒ Recon → ModDestType
>                           → Signal p () ModSignals
> eutModSignals recon md                   =
>   proc _                                 → do
>     aL1                                  ← doEnvelope kModEnvL                                   ⤙ ()
>     aL2                                  ← doLFO       kModLfoL                                  ⤙ ()
>     aL3                                  ← doLFO       kVibLfoL                                  ⤙ ()
>     let msig                             = ModSignals aL1 aL2 aL3
>     outA                                                                                         ⤙ msig
>   where
>     de                                   = snd $ recon ^. rVolAndModEnv
>     kModLfoL, kVibLfoL :: Maybe LFO
>     (kModEnvL, kModLfoL, kVibLfoL)       = case md of
>       ToPitch                            → ( de,      (recon ^. rM8n).mModLfo,    (recon ^. rM8n).mVibLfo)
>       ToFilterFc                         → ( de,      (recon ^. rM8n).mModLfo,    Nothing)
>       ToVolume                           → ( Nothing, (recon ^. rM8n).mModLfo,    Nothing)
>       _                                  →
>         error $ unwords["only ToPitch, ToFilterFc, and ToVolume supported in eutModSignals, not", show md]

Modulation ============================================================================================================

> eutModulate            :: ∀ p . Clock p ⇒ Recon → NoteVK
>                           → Signal p Double Double
> eutModulate recon notevk                   =
>   proc a1L                               → do
>     modSigL                              ← eutModSignals recon ToFilterFc                        ⤙ ()
>     a2L                                  ← addResonance recon notevk                             ⤙ (a1L, modSigL)
>     outA                                                                                         ⤙ a2L
>
> doEnvelope             :: ∀ p . Clock p ⇒ Maybe DevEnv
>                           → Signal p () Double
> doEnvelope                               = maybe (constA 1) makeSF
>   where
>     makeSF de
>       | traceNot trace_MSF False         = undefined
>       | otherwise                        = envLineSeg segs.sAmps segs.sDeltaTs
>       where
>         fName                            = "doEnvelope"
>         trace_MSF                        = T.unwords [fName, T.show (de ^. deEnvType), T.show (de ^. deDecayers), T.show $ sum segs.sDeltaTs, "=", T.show segs.sDeltaTs]
>
>         segs                             = de ^. deSegments

Amplification =========================================================================================================

> eutAmplify             :: ∀ p . Clock p ⇒ TimeFrame → Recon → VB.Vector Double → NoteVK
>                           → Signal p Double Double
> eutAmplify tf recon sweeps notevk        =
>   proc a1L → do
>     aenvL                                ← doEnvelope volEnv                                     ⤙ ()
>     aSweep                               ← doSweepingEnvelope (tf ^. tfSecsToPlay) eor           ⤙ ()
>     modSigL                              ← eutModSignals recon ToVolume                          ⤙ ()
>     let a2L                              =
>           a1L * aenvL * (aSweep / 100) * evaluateModSignals fName (recon ^. rM8n) ToVolume notevk modSigL
>     outA                                                                                         ⤙ a2L
>   where
>     fName                                = "eutAmplify"
>
>     eor                                  = if VB.null sweeps
>                                              then Left notevk.vkVel
>                                              else Right sweeps
>     volEnv                               = fst $ recon ^. rVolAndModEnv

Effects ===============================================================================================================

> eutEffectsMono       :: ∀ p . Clock p ⇒ SynthSwitches → Effects
>                         → Signal p Double Double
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
> eutEffectsStereo       :: ∀ p . Clock p ⇒ SynthSwitches → Effects → Effects
>                           → Signal p (Double, Double) (Double, Double)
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
> eutChorus              :: ∀ p . Clock p ⇒ Double → Double → Double
>                           → Signal p Double Double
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
> eutReverb              :: ∀ p . Clock p ⇒ Double
>                           → Signal p Double Double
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
> dcBlock                :: ∀ p . Clock p ⇒ Double
>                           → Signal p Double Double
> dcBlock characteristic                   = proc xn → do
>   rec
>     let yn             = xn - xn_l + characteristic * yn_l
>     xn_l               ← delay 0         ⤙ xn
>     yn_l               ← delay 0         ⤙ yn
>   outA ⤙ yn
>
> doSweepingEnvelope     :: ∀ p . Clock p ⇒ Double → Either Velocity (VB.Vector Double)
>                           → Signal p () Double
> doSweepingEnvelope secs                  = either (constA . fromIntegral) (doSweeps secs)
>
> doSweeps               :: ∀ p . Clock p ⇒ Double → VB.Vector Double
>                           → Signal p () Double
> doSweeps secs sweeps                     = envLineSeg segs.sAmps segs.sDeltaTs
>   where
>     segs               :: Segments       =
>       case VB.length sweeps of
>         2                                → segmentsFor2
>         4                                → segmentsFor4
>         _                                →
>           error $ unwords [show $ VB.length sweeps, "is illegal (not two or four) length for velo sweeping"]
>
>     step, midsection, leg
>                        :: Double 
>     step                                 = secs - 2 * minDeltaT
>     midsection                           = step / 8
>     leg                                  = step * 7 / 16
>
>     segmentsFor2, segmentsFor4
>                        :: Segments
>     segmentsFor2                         =
>       Segments
>         [0,      sweeps VB.! 0,    sweeps VB.! 1,         0,           0]
>         [ minDeltaT,       step,       minDeltaT,  minUseful]
>     segmentsFor4                         =
>       Segments
>         [   0,  sweeps VB.! 0,   sweeps VB.! 1,  sweeps VB.! 2,  sweeps VB.! 3,       0,            0]
>         [  minDeltaT,     leg,      midsection,         leg,            minDeltaT,    minUseful]

The End