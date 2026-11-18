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
> import Control.Lens
> import Data.Map.Strict ( Map )
> import qualified Data.Map.Strict         as Map
> import Data.Maybe ( fromMaybe )
> import Data.Ratio ( (%) )
> import Data.Text ( Text )
> import qualified Data.Text               as T
> import Data.Time
> import qualified Data.Vector.Strict      as VB
> import Euterpea.Music ( InstrumentName )
> import PLib.Music.SirenWork ( NPInstrumentName )
> import PLib.SoundFont.BootWork
> import PLib.SoundFont.Directives ( Directives )
> import PLib.SoundFont.Scoring
> import PLib.SoundFont.SFSpec
> import PLib.SoundFont.TabSection
> import PLib.SoundFont.Utility ( roundBy )

Main legend for Tournament report =====================================================================================

*Example* file list for Tournament report =============================================================================
2026-09-25 08:21:01.4114804 Eastern Daylight Time

0      "AspartameGM.sf2"                                                         
1      "ColomboGMGS2.sf2"                                                        

*Example* empirical entries from Tournament report ====================================================================
AcousticGrandPiano                                
                                                    weighted sum   stereo     resolution conforms   fuzzy      raw fuzz
                                                    (weights ->)   2          3 % 2      3          3          
1       HED's Wurly Piano                           11655          -1.0       2.8        1.0        6.0        220.5   
1       ShigisPiano                                 11360          -1.0       2.5        1.0        6.0        217.2   

=======================================================================================================================

> spacing                :: Int            = 11
> legend                 :: TabSection     = runSteps "tourney"
>   [  Row Clear
>    , CaptionL 8 "file"
>    , CaptionL 25 "inst"
>    , CaptionL 22 "zone"
>    , CaptionL 15 "weighted sum"
>    , CaptionL spacing "stereo"
>    , CaptionL spacing "resolution"
>    , CaptionL spacing "conforms"
>    , CaptionL spacing "fuzzy"
>    , CaptionU "raw fuzz"]
>
> empiricals             :: PerGMScored → TabSection
> empiricals scored                        = runSteps (either showGM showGM scored.pKind)
>   [  Row Adjacent
>    , Under legend "file"                 (T.show scored.pPerGMKey.pgkwFile)
>    , Under legend "inst"                 scored.szI
>    , Under legend "zone"                 (fromMaybe "" scored.mszP)
>    , Under legend "weighted sum"         (T.show scored.pArtifactGrade.pScore)
>    , Under legend "stereo"               (T.show $ roundBy 10 (dubs VB.! 0))
>    , Under legend "resolution"           (T.show $ roundBy 10 (dubs VB.! 1))
>    , Under legend "conforms"             (T.show $ roundBy 10 (dubs VB.! 2))
>    , Under legend "fuzzy"                (T.show $ roundBy 10 (dubs VB.! 3))
>    , Under legend "raw fuzz"             (T.show showAkr) ]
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
>
>   -- output all selections to the report file
>   writeReportByTabSections dives reportTournamentName tsStarted sections
>   where
>     
>     sections           :: VB.Vector (Either TabSection TabGroup)
>     sections                             = VB.fromList $
>       [Right filesGroup] ++ esI ++ esP
>
>     filesGroup                           = TabGroup "files" tabs
>       where
>         tabs                             = VB.map emitF vBootFiles
>
>         emitF          :: SFFileBoot → TabSection
>         emitF sffile                     = runSteps "each"
>           [  Row Clear
>            , CaptionL 8 (T.show $ sffile ^. zWordFBoot)
>            , CaptionL 80 (T.show $ sffile ^. zFilename)]
>
>     esI, esP           :: [Either TabSection TabGroup]
>     esI                                  = map (Right . uncurry doOneKind) (Map.toList pContI)
>     esP                                  = map (Right . uncurry doOneKind) (Map.toList pContP)
>
>     doOneKind          :: ∀ a. (Ord a, Show a, SFScorable a) ⇒ a → [PerGMScored] → TabGroup
>     doOneKind kind contestants           = TabGroup (showGM kind) (VB.cons whatKind ex)
>       where
>         whatKind                         = runSteps "whatKind"
>           [  Row Clear
>            , CaptionL 50 $ showGM kind
>            , Row Clear
>            , Recaption legend "weighted sum"
>            , Recaption legend "stereo"
>            , Recaption legend "resolution"
>            , Recaption legend "conforms"
>            , Recaption legend "fuzzy"
>            , Recaption legend "raw fuzz"
>            , Row Clear
>            , Under legend "weighted sum"         "(weights ->)"
>            , Under legend "stereo"               (T.show 2)
>            , Under legend "resolution"           (T.show (3 % 2))
>            , Under legend "conforms"             (T.show 3)
>            , Under legend "fuzzy"                (T.show 3)]
>         ex                               = VB.map empiricals (VB.fromList contestants)

emit standard output text detailing what choices we made for rendering GM items =======================================

> printChoices           :: (Map InstrumentName GMChoices, Map NPInstrumentName GMChoices)
>                           → [InstrumentName]
>                           → [NPInstrumentName]
>                           → ([(Bool, TabSection)], [(Bool, TabSection)])
> printChoices (choicesI, choicesP) is ps  = (map (extract choicesI) is, map (extract choicesP) ps)
>   where
>     extract            :: ∀ a. (Ord a) ⇒ Map a GMChoices → a → (Bool, TabSection)
>     extract choices kind                 = (found, tab)
>                                              where GMChoices found _ tab = choices Map.! kind
>
> printRost              :: Text → ([InstrumentName], [NPInstrumentName]) → TabSection
> printRost fName rost                     = runSteps "rost" steps
>   where
>     steps                                =
>       [   Row Clear
>         , Unblocked fName
>         , Blanks 2, Unblocked $ T.show $ fst rost
>         , Blanks 2, Unblocked $ T.show (map showGM (snd rost))]

The End