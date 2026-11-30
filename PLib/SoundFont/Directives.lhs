> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE UnicodeSyntax #-}

Directives
William Clements
December 12, 2025

> module PLib.SoundFont.Directives (
>          allOn
>        , allOff
>        , defDirectives
>        , defSynthSwitches
>        , Directives(..)
>        , lowScan
>        , okDirectives
>        , ReportVerbosity(..)
>        , SynthSwitches(..) ) where
>
> import Data.Ratio ( (%) )
> import Data.Text (Text)
> import Data.Time
> import PLib.SoundFont.Utility
  
configuration ("Directives") ==========================================================================================

> data ReportVerbosity                     =
>   ReportVerbosity {
>     dForPassage        :: Rational
>   , dForRanges         :: Rational
>   , dForScan           :: Rational
>   , dForTournament     :: Rational} deriving (Eq, Show)
> okReportVerbosity      :: ReportVerbosity → Bool
> okReportVerbosity rv                     = 
>      inCanonicalRange rv.dForPassage
>   && inCanonicalRange rv.dForRanges
>   && inCanonicalRange rv.dForScan
>   && inCanonicalRange rv.dForTournament
>   where
>     inCanonicalRange                     = inARange (0::Rational, 1::Rational)
> allOn, allOff, lowScan :: ReportVerbosity
> allOn                                    =
>   ReportVerbosity 1 1 1 1
> allOff                                   =
>   ReportVerbosity 0 0 0 0
> lowScan                                  =
>   ReportVerbosity 1 1 (1 % 10) 1
>
> data SynthSwitches                       =
>   SynthSwitches {
>     useEnvelopes       :: !Bool
>   , usePassages        :: !Bool
>   , useInflections     :: !Bool
>   , useModulators      :: !Bool
>   , useDefModulators   :: !Bool
>   , useNoteBending     :: !Bool
>   , usePitchCorrection :: !Bool
>   , useAttenuation     :: !Bool
>   , useLoopSwitching   :: !Bool
>   , useReverb          :: !Bool
>   , useChorus          :: !Bool
>   , usePan             :: !Bool
>   , useDCBlock         :: !Bool
>   , useLFO             :: !Bool
>   , chorusRate         :: !Double
>   , chorusDepth        :: !Double
>   , noStereoNoPan      :: !Bool
>   , normalizingOutput  :: !Bool
>   , vetEnvelopes       :: !Bool
>   , dropFraction       :: !Rational}
>   deriving (Eq, Show)

useLFO
-- False to suppress all uses of the low frequency oscillator

> defSynthSwitches       :: SynthSwitches
> defSynthSwitches                         =
>   SynthSwitches
>     True
>     True
>     True
>     True
>     True
>     True
>     True
>     True
>     True
>     True
>     True
>     True
>     True
>     True
>     5.0
>     0.0001
>     True
>     True
>     True
>     0
>
> data Directives                          =
>   Directives {
>     client             :: !Text
>   , inception          :: !UTCTime
>
>   , lotSize            :: Int
>   , crossInstrumentPairing
>                        :: !Bool
>   , doAbsorption       :: !Bool
>   , fixBadNames        :: !Bool
>   , hackWildJumps      :: !Bool
>   , hackWildMidiValues :: !Bool
>   , multipleCompetes   :: !Bool
>   , narrowRosterForBoot
>                        :: !Bool
>   , narrowRosterForRuntime
>                        :: !Bool
>   , parallelPairing    :: !Bool
>   , linklessPairing    :: !Bool
>   , switchBadStereoZonesToMono
>                        :: !Bool
>   , skipGlissandi      :: !Bool
>
>   , proConRatio        :: !Rational
>   , absorbThreshold    :: !Rational
>
>   , synthSwitches      :: !SynthSwitches
>
>   , dReportVerbosity   :: ReportVerbosity}
>   deriving (Eq, Show)

Client (elsewhere) can override Directives, especially the one named "client". ========================================
defDirectives                              = operational defaults for all directives
baseDives                                  = what defaults would be in a more perfect world

> defDirectives          :: Directives
> defDirectives                            =
>   baseDives
>     {   client                           = "sandbox"
>       , hackWildJumps                    = True
>       , hackWildMidiValues               = True
>       , synthSwitches                    = baseDives.synthSwitches{ useNoteBending = False}
>       , dReportVerbosity                 = allOn}
>   where
>     baseDives                            =
>       Directives
>         ""
>         (UTCTime (ModifiedJulianDay 0) 0)
>         524_288 {- 2^19 -}
>         True
>         True
>         True
>         False
>         False
>         True
>         True
>         True
>         True
>         True
>         False
>         False
>         (4/3)
>         (4/5)
>         defSynthSwitches
>         allOff
>
> okDirectives           :: Directives → Bool
> okDirectives dives                       = 
>   okReportVerbosity dives.dReportVerbosity
>   && okSwitches dives.synthSwitches
>   && inARange (1 % 10,  10 % 1           ) dives.proConRatio     -- higher ratio deadens effect of con component
>   && inARange (1 % 10,       1           ) dives.absorbThreshold -- lower threshold increases absorptions
>   && inARange (64, 536_870_912 {- 2^29 -}) dives.lotSize
>
> okSwitches             :: SynthSwitches → Bool
> okSwitches sw                            =
>   (sw.useModulators || not sw.useDefModulators)                  -- no default m8rs if no m8rs
>   && inARange (0.1,        100           ) sw.chorusRate
>   && inARange (0.00001,    1.1           ) sw.chorusDepth
>   && inARange (0,            1           ) sw.dropFraction       -- higher value reduces sustain length

Remarks on directives and defaults 18-Mar-2026:

1. hackWildJumps and hackWildMidiValues are intended to be off by default. But, in practice, we trade off in favor
   of a higher "success" rate. Typical glitches that are thus masked are usually not interesting. However, the ugly
   side of the tradeoff is loss in diagnostic clarity when chasing actual bugs.
2. dReportVerbosity is intended to be allOff by default for performance. Setting it to allOn for diagnostic value.
3. synthSwitches are intended to be all on. Currently opting out of note bending. Troubleshooting experiments are
   the usual reason for overriding something in synthSwitches.

The End