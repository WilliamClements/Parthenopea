> {-# LANGUAGE OverloadedStrings #-}

EnvelopesTest
William Clements
June 22, 2024

> module PLib.Repro.EnvelopesTest ( envelopesTests ) where
>
> import Data.Maybe
> import qualified Data.Text.IO            as TIO
> import PLib.Repro.Chart
> import PLib.Repro.Zone
> import PLib.Repro.ZoneWork
> import PLib.SoundFont.Utility

Envelopes-related tests ===============================================================================================

> testDe1Envelope
>   , testDe2Envelope
>   , testLongNoteEnvelope
>   , testShortNoteEnvelope
>                        :: IO Bool
>
> envelopesTests         :: [IO Bool]
> envelopesTests                           = [ testDe1Envelope
>                                            , testDe2Envelope
>                                            , testLongNoteEnvelope
>                                            , testShortNoteEnvelope]
>
> testDe1Envelope                          = do
>   TIO.putStrLn $ analyzeDevEnv de1Envelope
>   chartEnvelope "ctrde1" de1Envelope ctrRate
>
> testDe2Envelope                          = do
>   TIO.putStrLn $ analyzeDevEnv de2Envelope
>   chartEnvelope "ctrde2" de2Envelope ctrRate
>
> testLongNoteEnvelope                     = testDe1Envelope -- chartEnvelope "ctrLongNote" eLongNoteEnvelope ctrRate
>
> testShortNoteEnvelope                    = testDe1Envelope -- chartEnvelope "slwShortNote" eShortNoteEnvelope slwRate
>
> de1Envelope -- , de2Envelope, eLongNoteEnvelope, eShortNoteEnvelope
>                        :: DevEnv
>
> de1Envelope                              =
>   fromMaybe (invokeError "Failed to layout DevEnv") ((layoutDevEnv keyUpT . prepareDevEnv) deBase)
>   where
>     fSusLevel                            = 0.75
>     keyUpT                               = 100 * minUseful
>     deBase                               =
>       makeDevEnv
>         VolumeEnv
>         fSusLevel
>         (10 * minUseful)
>         (20 * minUseful)
>         (40 * minUseful)
>         (20 * minUseful)
>         (20 * minUseful)
>
> de2Envelope                              =
>   fromMaybe (invokeError "Failed to layout DevEnv") ((layoutDevEnv keyUpT . prepareDevEnv) deBase)
>   where
>     fSusLevel                            = 0.25
>     keyUpT                               = 0.5
>     deBase                               =
>       makeDevEnv
>         VolumeEnv
>         fSusLevel
>         minUseful
>         0.1
>         0.2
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