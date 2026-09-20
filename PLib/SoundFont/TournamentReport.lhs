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
> import Data.Map.Strict ( Map )
> import qualified Data.Map.Strict         as Map
> import Data.Maybe
> import Data.Ratio
> import Data.Text ( Text )
> import qualified Data.Text               as T
> import Data.Time
> import qualified Data.Vector.Strict      as VB
> import Euterpea.Music
> import PLib.Music.SirenWork
> import PLib.SoundFont.BootWork
> import PLib.SoundFont.Directives
> import PLib.SoundFont.Scoring
> import PLib.SoundFont.SFSpec
> import PLib.SoundFont.TabSection
> import PLib.SoundFont.Utility

Main legend for Tournament report =====================================================================================

> spacing                :: Int            = 12
> legend                 :: TabSection     = runSteps "tourney"
>   [  Row "#legend"
>    , CaptionL 8 "file"
>    , CaptionL 22 "inst"
>    , CaptionL 28 "zone"
>    , CaptionL 15 "weighted sum"
>    , CaptionL spacing "stereo"
>    , CaptionL spacing "resolution"
>    , CaptionL spacing "conforms"
>    , CaptionL spacing "fuzzy"
>    , CaptionU "raw fuzz"]
>
> empiricals             :: PerGMScored → [TabStep]
> empiricals scored                        =
>    [   Row "#empiricals"
>      , Under legend "file"               (T.show scored.pPerGMKey.pgkwFile)
>      , Under legend "inst"               scored.szI
>      , Under legend "zone"               (fromMaybe "" scored.mszP)
>      , Under legend "weighted sum"       (T.show scored.pArtifactGrade.pScore)
>      , Under legend "stereo"             (T.show $ roundBy 10 (dubs VB.! 0))
>      , Under legend "resolution"         (T.show $ roundBy 10 (dubs VB.! 1))
>      , Under legend "conforms"           (T.show $ roundBy 10 (dubs VB.! 2))
>      , Under legend "fuzzy"              (T.show $ roundBy 10 (dubs VB.! 3))
>      , Under legend "raw fuzz"           (T.show showAkr) ]
>   where
>     showAkr            :: Double         = roundBy 10 scored.pAgainstKindResult
>     dubs                                 = VB.fromList scored.pArtifactGrade.pEmpiricals
>
> writeTournamentReport  :: Directives
>                           → VB.Vector SFFileBoot
>                           → (Map InstrumentName [PerGMScored], Map NPInstrumentName [PerGMScored])
>                           → IO ()
> writeTournamentReport dives vBootFiles (pContI, pContP)
>                                          = do
>   tsStarted                              ← getZonedTime
>   -- output all selections to the report file
>   writeReportByTabSections dives reportTournamentName tsStarted sections
>   where
>     filesTab           :: TabSection     =
>       let
>         emitF          :: SFFileBoot → [TabStep]
>         emitF sffile                     =
>           [  Row "file"
>            , CaptionL 7 (T.show sffile.zWordFBoot)
>            , CaptionL 74 (T.show sffile.zFilename)]
>       in
>         runSteps "filesTab" (concatMap emitF (VB.toList vBootFiles))
>
>     esI                                  = concatMap (uncurry doEmpiricals) (Map.toList pContI)
>     esP                                  = concatMap (uncurry doEmpiricals) (Map.toList pContP)
>
>     weights          :: TabSection     = runSteps "weights"
>       [  Row "#weights"
>        , Under legend "weighted sum"       "(weights ->)"
>        , Under legend "stereo"             (T.show 2)
>        , Under legend "resolution"         (T.show (3 % 2))
>        , Under legend "conforms"           (T.show 3)
>        , Under legend "fuzzy"              (T.show 3)]
>     sections                             =
>           [filesTab, legend, weights] ++ esI
>        ++ [filesTab, legend, weights] ++ esP

emit standard output text detailing what choices we made for rendering GM items =======================================

> printChoices           :: (Map InstrumentName GMChoices, Map NPInstrumentName GMChoices)
>                           → [InstrumentName]
>                           → [NPInstrumentName]
>                           → ([(Bool, [TabStep])], [(Bool, [TabStep])])
> printChoices (choicesI, choicesP) is ps  = (map (extract choicesI) is, map (extract choicesP) ps)
>   where
>     extract            :: ∀ a. (Ord a) ⇒ Map a GMChoices → a → (Bool, [TabStep])
>     extract choices kind                 = (found, steps)
>                                              where GMChoices found _ steps = choices Map.! kind
>
> doEmpiricals           :: ∀ a. (Ord a, Show a, SFScorable a) ⇒ a → [PerGMScored] → [TabSection]
> doEmpiricals kind contestants            = [prolog] ++ [ex] ++ [epilog]
>   where
>     prolog, epilog     :: TabSection
>     ex                 :: TabSection
>
>     prolog                               = runSteps "prolog" [Row "#prolog", CaptionL 50 $ showGM kind]
>     ex                                   = runSteps "empiricals" (concatMap empiricals contestants)
>     epilog                               = runSteps "epilog" [Row "#epilog"]
>
> printRost              :: Text → ([InstrumentName], [NPInstrumentName]) → TabSection
> printRost fName rost                     = runSteps "rost" steps
>   where
>     steps                                =
>       [   Row "#rost"
>         , Unblocked fName
>         , Blanks 2, Unblocked $ T.show $ fst rost
>         , Blanks 2, Unblocked $ T.show (map showGM (snd rost))]

The End