> {-# LANGUAGE Arrows #-}
> {-# LANGUAGE UnicodeSyntax #-}

SynthesizerTest
William Clements
March 2, 2024

> module PLib.Repro.SynthesizerTest ( synthesizerTests ) where
>
> import qualified Data.Audio              as A
> import qualified Data.Vector.Unboxed     as VU
> import Euterpea.IO.Audio.Basics ( outA )
> import Euterpea.IO.Audio.Types ( Clock(..), AudRate, Signal )
> import PLib.Debug ( aEqual )
> import PLib.Repro.Modulation
> import PLib.Repro.Zone
> import PLib.Repro.ZoneWork
> import PLib.SoundFont.SFSpec
> import PLib.SoundFont.Utility
  
Synthesizer-related tests =============================================================================================

> defRecon               :: Recon
> defRecon                                 =
>   let
>     pzk                                  = PreZoneKey 0 0 0 0
>   in
>     Recon
>       pzk
>       A.ContLoop 44100 defApplied
>       60   100
>       0   (Just $ defDevEnv VolumeEnv pzk, Just $ defDevEnv (ModulationEnv defModTriple) pzk)
>       Nothing defModulation (Just defEffects)
>
> defEffects             :: Effects
> defEffects                               = Effects 0 0 0
>
> driveDriver            :: ∀ p. Clock p ⇒ Signal p () Double
> driveDriver                              = proc _ → do
>   x                                      ← driver (TimeFrame 1 True 1 ) defRecon 0.1 ⤙ ()
>   outA                                                                                 ⤙ x
>   where
>     driver             :: TimeFrame → Recon → Double → Signal p () Double
>     driver _ _ _                         = constA 1    
> 
> checkSignal            :: ∀ p. Clock p ⇒ Double → Signal p () Double → IO Bool
> checkSignal nSecs sf                     = do
>   let dubs                               = toSampleDubs nSecs sf
>   let sr                                 = rate (undefined :: p)
>   print $ VU.length dubs
>   print $ VU.maximum $ VU.map abs dubs
>   return $ aEqual (truncate (nSecs * sr)) (VU.length dubs)
> 
> testSlw, testAud       :: Double → IO Bool
>
> synthesizerTests       :: [IO Bool]
> synthesizerTests                         = [testSlw 1, testSlw 10, testAud 1, testAud 10]
>
> testSlw nSecs                            = do
>   let sf :: Signal SlwRate () Double     = driveDriver
>   checkSignal nSecs sf
>   
> testAud nSecs                            = do
>   let sf :: Signal AudRate () Double     = driveDriver
>   checkSignal nSecs sf

The End 