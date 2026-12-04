> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE UnicodeSyntax #-}

EnvelopesTest
William Clements
June 22, 2024

> module PLib.Repro.EnvelopesTest ( envelopesTests ) where
>
> import Data.Maybe
> import Data.Text ( Text )
> import qualified Data.Text               as T
> import Optics.Core
> import PLib.Repro.Chart
> import PLib.Repro.Zone
> import PLib.Repro.ZoneWork
> import PLib.SoundFont.Directives
> import PLib.SoundFont.SFSpec
> import PLib.SoundFont.Utility

Envelopes-related tests ===============================================================================================

> keyUpMissesEverything
>   , testDe1Envelope
>   , testDe2Envelope
>   , testLongNoteEnvelope
>   , testShortNoteEnvelope
>                        :: IO Bool
>
> envelopesTests         :: [IO Bool]
> envelopesTests                           = [ keyUpMissesEverything
>                                            , testDe1Envelope
>                                            , testDe2Envelope]
>
> testRate                                 = ctrRate
>
> testEnvelope           :: DevEnv → Text → IO Bool
> testEnvelope de name                      = do
>   chartEnvelope ("ctr" `T.append` name) de (de ^. deDropT) testRate
>
> keyUpMissesEverything                    = testEnvelope de0 "keyUpMissesEverything"
>
> testDe1Envelope                          = testEnvelope de1 "de1"
>
> testDe2Envelope                          = testEnvelope de2 "de2"
>
> testLongNoteEnvelope                     = testDe1Envelope -- chartEnvelope "ctrLongNote" eLongNoteEnvelope ctrRate
>
> testShortNoteEnvelope                    = testDe1Envelope -- chartEnvelope "slwShortNote" eShortNoteEnvelope slwRate
>
> de0, de1, de2          :: DevEnv
>
> de0                                      =
>   fromMaybe (invokeError "Failed to layoutDevEnv") (layoutDevEnv keyUpT deBase)
>   where
>     fSusLevel                            = 0.75
>     keyUpT                               = 300 * minUseful
>     fakepzk                              = PreZoneKey 0 0 0 0
>     deBase                               =
>       makeDevEnv
>         VolumeEnv
>         fakepzk
>         fSusLevel
>         (10 * minUseful)
>         (20 * minUseful)
>         (40 * minUseful)
>         (20 * minUseful)
>         (20 * minUseful)
>
> de1                                      =
>   fromMaybe
>     (invokeError "Failed to layoutDevEnv")
>     (Just deBase
>       >>= layoutDevEnv keyUpT
>       >>= emitDevEnv defSynthSwitches dropT)
>   where
>     fSusLevel                            = 0.6
>     keyUpT                               = 100 * minUseful
>     dropT                                = 120 * minUseful
>     fakepzk                              = PreZoneKey 0 0 0 0
>     deBase                               =
>       makeDevEnv
>         VolumeEnv
>         fakepzk
>         fSusLevel
>         (1   * minUseful)
>         (5   * minUseful)
>         (40  * minUseful)
>         (100 * minUseful)
>         (175 * minUseful)
>
> de2                                      =
>   fromMaybe
>     (invokeError "Failed to layoutDevEnv")
>     (Just deBase
>       >>= layoutDevEnv keyUpT
>       >>= emitDevEnv defSynthSwitches dropT)
>   where
>     fSusLevel                            = 0.25
>     keyUpT                               = 0.9
>     dropT                                = 1.0
>     fakepzk                              = PreZoneKey 0 0 0 0
>     deBase                               =
>       makeDevEnv
>         VolumeEnv
>         fakepzk
>         fSusLevel
>         minUseful
>         0.1
>         0.3
>         0.9
>         0.3
> {-
> de2Envelope                              = 
>   FEnvelope
>     Nothing
>     0.5
>     Nothing
>     minDeltaT
>     minUseful
>     0.2
>     10.0
>     0.2
> eLongNoteEnvelope                        =
>   FEnvelope
>     Nothing
>     0.09
>     Nothing
>     minDeltaT
>     minDeltaT
>     minDeltaT
>     0.8
>     minDeltaT
> eLongNoteTimeFrame                       =
>   TimeFrame
>     1.2
>     4.5
>     4.5
>     True
> eShortNoteEnvelope                       =
>   FEnvelope
>     Nothing
>     1
>     Nothing
>     minDeltaT
>     0.05
>     minDeltaT
>     minDeltaT
>     minDeltaT
> eShortNoteTimeFrame                      =
>   TimeFrame
>     1.2
>     0.02
>     0.02
>     False
> -}

The End