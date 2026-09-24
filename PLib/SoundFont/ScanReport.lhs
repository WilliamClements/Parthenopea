> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE UnicodeSyntax #-}

ScanReport
William Clements
October 5, 2025

> module PLib.SoundFont.ScanReport ( writeScanReport ) where
>
> import Data.List
> import Data.Map.Strict ( Map )
> import qualified Data.Map.Strict         as Map
> import Data.Ord ( Down(Down) )
> import Data.Text ( Text )
> import qualified Data.Text               as T
> import Data.Time
> import qualified Data.Vector.Strict      as VB
> import PLib.SoundFont.BootWork
> import PLib.SoundFont.Directives
> import PLib.SoundFont.Scoring
> import PLib.SoundFont.SFSpec
> import PLib.SoundFont.TabSection

Main legends for Scan report ==========================================================================================

> legendSummary          :: TabSection
> legendSummary                            = runSteps "summary"
>   [  Row Clear
>    , CaptionL 16 "count"
>    , CaptionL 24 "disposition"
>    , CaptionL 32 "impact"
>    , CaptionU "function"]
>
> emitHisto              :: Text → ((Disposition, Impact, Text), Int) → TabSection
> emitHisto tabName ((dispo, impact, function), count)
>                                          = runSteps tabName
>   [  Row Clear
>    , Under legendSummary "count"        (T.show count)
>    , Under legendSummary "disposition"  (T.show dispo)
>    , Under legendSummary "impact"       (T.show impact)
>    , Under legendSummary "function"     function]
>
> legendScan             :: TabSection
> legendScan                               = runSteps "scan"
>   [  Row Adjacent
>    , CaptionL 24 "disposition"
>    , CaptionL 32 "impact"
>    , CaptionL 52 "function"
>    , CaptionU "clue"]
>
> procScan               :: Scan → TabSection
> procScan scan                            = runSteps "scan"
>   [  Row Adjacent
>    , Under legendScan "disposition" (T.show scan.sDisposition)
>    , Under legendScan "impact"      (T.show scan.sImpact)
>    , Under legendScan "function"    scan.sFunction
>    , Under legendScan "clue"        scan.sClue]

executive =============================================================================================================

> writeScanReport        :: Directives → VB.Vector SFFileBoot → ResultDispositions → IO ()
> writeScanReport dives bootFiles rd
>                                          = do
>   tsStarted                              ← getZonedTime
>   -- output all selections to the report file
>   let esSampleSummary  :: [TabSection]   = summarize rd.preSampleDispos
>   let esInstSummary                      = summarize rd.preInstDispos
>   let esPreZoneSummary                   = summarize rd.preZoneDispos
>
>   writeReportByTabSections
>     dives
>     reportScanName
>     tsStarted
>     (VB.fromList
>       [  Right (TabGroup "Shdr summary" esSampleSummary)
>        , Right (TabGroup "Inst summary" esInstSummary)
>        , Right (TabGroup "Zone summary" esPreZoneSummary)
>        , Right (TabGroup "SHdr scan" esSampleScan)
>        , Right (TabGroup "Inst scan" esInstScan)
>        , Right (TabGroup "Zone scan" esPreZoneScan)])
>
>   where
>     verbo                                = dives.dReportVerbosity
>     skipList           :: [Disposition]  = if verbo.dForScan < (1/2)
>                                              then [Accepted, Modified, NoChange]
>                                              else []
>     suppressScans      :: Bool           = verbo.dForScan < (1/3)
>
>     esSampleScan       :: [TabSection]   = if suppressScans then [] else procMap rd.preSampleDispos
>     esInstScan                           = if suppressScans then [] else procMap rd.preInstDispos
>     esPreZoneScan                        = if suppressScans then [] else procMap rd.preZoneDispos
>
>     summarize          :: ∀ r . (SFKeyType r) ⇒ Map r [Scan] → [TabSection]
>     summarize sm                         =
>       let
>         hs                               = sortOn (Down . snd) $ Map.toList $ Map.foldr histo Map.empty sm
>         tk             :: Text           = if Map.null sm
>                                              then ""
>                                              else sfcat $ head $ Map.keys sm
>         tabName                          = T.unwords ["histo", tk]
>
>         histo ss smFold                  = foldr (bump . get) smFold ss
>         bump dispo                       = Map.insertWith (+) dispo 1
>         get trip                         = (trip.sDisposition, trip.sImpact, trip.sFunction)
>       in
>         map (emitHisto tabName) hs
>
>     procMap            :: ∀ r . (SFKeyType r, Show r) ⇒ Map r [Scan] → [TabSection]
>     procMap sm                           =
>       let
>         emitKey        :: [TabSection] → r → [Scan] → [TabSection]
>         emitKey soFar k ss               = soFar ++ procKey k ss
>       in
>         Map.foldlWithKey emitKey [] sm
>
>     procKey            :: ∀ r . (SFKeyType r, Show r) ⇒ r → [Scan] → [TabSection]
>     procKey k ssIn                       =
>       let
>         ssOut                            = filter keep ssIn
>                                              where keep ss = ss.sDisposition `notElem` skipList
>         sffileBoot                       = bootFiles VB.! wfile k
>
>         prolog         :: TabSection     = runSteps (T.unwords ["scan", sfcat k])
>           [  Row Adjacent
>            , Unblocked $ T.show k
>            , Blanks 5
>            , Unblocked sffileBoot.zFilename
>            , Blanks 5
>            , Unblocked $ kname k sffileBoot.zFileArrays ]
>       in
>         if null ssOut
>           then []
>           else prolog : map procScan ssIn

The End