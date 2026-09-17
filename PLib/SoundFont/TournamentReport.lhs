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

Main legend for Tournament report =====================================================================================

> spacing                :: Int            = 7
> legend                 :: TabSection     =
>   runSteps 
>     [  Row "#legend"
>      , CaptionL 8 "file"
>      , CaptionL 22 "inst"
>      , CaptionL 28 "zone"
>      , CaptionL 15 "overall"
>      , CaptionL spacing "hints"
>      , CaptionL spacing "stereo"
>      , CaptionL spacing "24-bit"
>      , CaptionL spacing "resoln"
>      , CaptionL spacing "confrm"
>      , CaptionL spacing "fuzzy"
>      , CaptionR 14 "raw fuzz"]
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
>           [   Row "file"
>             , CaptionL 7 (T.show sffile.zWordFBoot)
>             , CaptionL 74 (T.show sffile.zFilename)]
>       in
>         runSteps $ concatMap emitF (VB.toList vBootFiles)
>
>     esI                                  = concatMap (uncurry dumpContestants) (Map.toList pContI)
>     esP                                  = concatMap (uncurry dumpContestants) (Map.toList pContP)
>
>     weights          :: TabSection     =
>         runSteps
>           [   Row "#weights"
>             , Under legend "overall" "weights"
>             , Under legend "hints" (T.show 10)
>             , Under legend "stereo" (T.show 2)
>             , Under legend "24-bit" (T.show 0)
>             , Under legend "resoln" (T.show (3 % 2))
>             , Under legend "confrm" (T.show 3)
>             , Under legend "fuzzy" (T.show 3)]
>     sections                             =
>           [filesTab, legend, weights] ++ esI
>        ++ [filesTab, legend, weights] ++ esP

emit standard output text detailing what choices we made for rendering GM items =======================================

> printChoices           :: (Map InstrumentName GMChoices, Map NPInstrumentName GMChoices)
>                           → [InstrumentName]
>                           → [NPInstrumentName]
>                           → ([(Bool, [TabStep])], [(Bool, [TabStep])])
> printChoices (zI, zP) is ps              = (map (extract zI) is, map (extract zP) ps)
>   where
>     extract            :: ∀ a. (Ord a) ⇒ Map a GMChoices → a → (Bool, [TabStep])
>     extract choices kind                 = (found, tab) -- WOX
>                                              where GMChoices found _ tab = choices Map.! kind
>
> dumpContestants        :: ∀ a. (Ord a, Show a, SFScorable a) ⇒ a → [PerGMScored] → [TabSection]
> dumpContestants kind contestants         = [prolog] ++ [ex] ++ [epilog]
>   where
>     prolog, epilog     :: TabSection
>     ex                 :: TabSection
>
>     prolog                               = runSteps [Row "#prolog", CaptionL 50 $ showGM kind]
>     ex                                   = runSteps $ concatMap dumpContestant contestants
>     epilog                               = runSteps [Row "#epilog"]
>
> dumpContestant         :: PerGMScored → [TabStep]
> dumpContestant scored                    = ex
>   where
>     showAkr            :: Double         = roundBy 10 scored.pAgainstKindResult
>     dubs                                 = VB.fromList scored.pArtifactGrade.pEmpiricals
> 
>     ex = [   Row "#empire"
>            , Under legend "file"         (T.show scored.pPerGMKey.pgkwFile)
>            , Under legend "inst"         scored.szI
>            , Under legend "zone"         (fromMaybe "" scored.mszP)
>            , Under legend "overall"      (T.show scored.pArtifactGrade.pScore)
>            , Under legend "hints"        (T.show $ roundBy 10 (dubs VB.! 0))
>            , Under legend "stereo"       (T.show $ roundBy 10 (dubs VB.! 1))
>            , Under legend "24-bit"       (T.show $ roundBy 10 (dubs VB.! 2))
>            , Under legend "resoln"       (T.show $ roundBy 10 (dubs VB.! 3))
>            , Under legend "confrm"       (T.show $ roundBy 10 (dubs VB.! 4))
>            , Under legend "fuzzy"        (T.show $ roundBy 10 (dubs VB.! 5))
>            , Under legend "raw fuzz"     (T.show showAkr) ]
>
> printRost              :: Text → ([InstrumentName], [NPInstrumentName]) → TabSection
> printRost fName rost                     = runSteps steps
>   where
>     steps                                =
>       [   Row "#rost"
>         , Unblocked fName
>         , Blanks 2, Unblocked $ T.show $ fst rost
>         , Blanks 2, Unblocked $ T.show (map showGM (snd rost))]

The End