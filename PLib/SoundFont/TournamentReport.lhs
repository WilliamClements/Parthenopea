> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE UnicodeSyntax #-}

TournamentReport
William Clements
October 5, 2025

> module PLib.SoundFont.TournamentReport
>        ( printChoices
>        , printRost
>        , writeTournamentReport ) where
>
> import qualified Control.Monad           as CM
> import Data.Map.Strict ( Map )
> import qualified Data.Map.Strict         as Map
> import Data.Maybe
> import Data.Ratio
> import Data.Text ( Text )
> import qualified Data.Text               as T
> import qualified Data.Vector.Strict      as VB
> import Debug.Trace
> import Euterpea.Music
> import PLib.Debug
> import PLib.Music.SirenWork
> import PLib.SoundFont.BootWork
> import PLib.SoundFont.Directives
> import PLib.SoundFont.Scoring
> import PLib.SoundFont.SFSpec
> import PLib.SoundFont.TabSection
> import PLib.SoundFont.Utility
>
> writeTournamentReport  :: Directives
>                           → VB.Vector SFFileBoot
>                           → (Map InstrumentName [PerGMScored], Map NPInstrumentName [PerGMScored])
>                           → IO ()
> writeTournamentReport dives vBootFiles (pContI, pContP)
>                                          = do
>   CM.when diagnosticsEnabled             (traceIO $ unwords [fName, show (length pContI, length pContP)])
>
>   -- output all selections to the report file
>   writeReportByTabSections dives reportTournamentName sections
>   where
>     fName                                = "writeTournamentReport"
>
>     filesTab           :: TabSection     =
>       let
>         emitF          :: SFFileBoot → [TabStep]
>         emitF sffile                     =
>           [   OpenRow "file"
>             , AddItemL 7 (T.show sffile.zWordFBoot)
>             , AddItemL 74 (T.show sffile.zFilename)]
>       in
>         runSteps $ concatMap emitF (VB.toList vBootFiles)
>
>     esI                                  = concatMap (uncurry dumpContestants) (Map.toList pContI)
>     esP                                  = concatMap (uncurry dumpContestants) (Map.toList pContP)
>
>     weights          :: TabSection     =
>         runSteps
>           [   OpenRow "#weights"
>             , LinkToOther legend "hints" (T.show 10)
>             , LinkToOther legend "stereo" (T.show 2)
>             , LinkToOther legend "24-bit" (T.show 0)
>             , LinkToOther legend "resoln" (T.show (3 % 2))
>             , LinkToOther legend "confrm" (T.show 3)
>             , LinkToOther legend "fuzzy" (T.show 3)]
>     sections                             =
>           [filesTab, legend, weights] ++ esI
>        ++ [filesTab, legend, weights] ++ esP
>
> spacing                :: Int            = 7
> legend                 :: TabSection     =
>         runSteps 
>           [   OpenRow "#legend"
>             , AddCaptionL 8 "file"
>             , AddCaptionL 22 "inst"
>             , AddCaptionL 28 "zone"
>             , AddCaptionL 15 "overall"
>             , AddCaptionL spacing "hints"
>             , AddCaptionL spacing "stereo"
>             , AddCaptionL spacing "24-bit"
>             , AddCaptionL spacing "resoln"
>             , AddCaptionL spacing "confrm"
>             , AddCaptionL spacing "fuzzy"
>             , AddCaptionR 14 "raw fuzz"]

emit standard output text detailing what choices we made for rendering GM items =======================================

> printChoices           :: (Map InstrumentName GMChoices, Map NPInstrumentName GMChoices)
>                           → [InstrumentName]
>                           → [NPInstrumentName]
>                           → ([(Bool, TabSection)], [(Bool, TabSection)])
> printChoices (zI, zP) is ps              = (map (extract zI) is, map (extract zP) ps)
>   where
>     extract            :: ∀ a. (Ord a) ⇒ Map a GMChoices → a → (Bool, TabSection)
>     extract choices kind                 = (found, tab) -- WOX
>                                              where GMChoices found _ tab = choices Map.! kind
>
> dumpContestants        :: ∀ a. (Ord a, Show a, SFScorable a) ⇒ a → [PerGMScored] → [TabSection]
> dumpContestants kind contestants         = [prolog] ++ ex ++ [epilog]
>   where
>     prolog, epilog     :: TabSection
>     ex                 :: [TabSection]
>
>     prolog                               = runSteps [OpenRow "#prolog", AddItemL 50 $ showGM kind]
>     ex                                   = map dumpContestant contestants
>     epilog                               = runSteps [OpenRow "#epilog"]
>
> dumpContestant         :: PerGMScored → TabSection
> dumpContestant scored                    = runSteps ex
>   where
>     showAkr            :: Double         = roundBy 10 scored.pAgainstKindResult
>     dubs                                 = VB.fromList scored.pArtifactGrade.pEmpiricals
> 
>     ex = [   OpenRow "#empire"
>            , LinkToOther legend "file"         (T.show scored.pPerGMKey.pgkwFile)
>            , LinkToOther legend "inst"         scored.szI
>            , LinkToOther legend "zone"         (fromMaybe "" scored.mszP)
>            , LinkToOther legend "overall"      (T.show scored.pArtifactGrade.pScore)
>            , LinkToOther legend "hints"        (T.show $ roundBy 10 (dubs VB.! 0))
>            , LinkToOther legend "stereo"       (T.show $ roundBy 10 (dubs VB.! 1))
>            , LinkToOther legend "24-bit"       (T.show $ roundBy 10 (dubs VB.! 2))
>            , LinkToOther legend "resoln"       (T.show $ roundBy 10 (dubs VB.! 3))
>            , LinkToOther legend "confrm"       (T.show $ roundBy 10 (dubs VB.! 4))
>            , LinkToOther legend "fuzzy"        (T.show $ roundBy 10 (dubs VB.! 5))
>            , LinkToOther legend "raw fuzz"     (T.show showAkr) ]
>
> printRost              :: Text → ([InstrumentName], [NPInstrumentName]) → TabSection
> printRost fName rost                     = runSteps steps
>   where
>     steps                                =
>       [   OpenRow "#rost"
>         , Unblocked fName
>         , Blanks 2, Unblocked $ T.show $ fst rost
>         , Blanks 2, Unblocked $ T.show (map showGM (snd rost))]

The End