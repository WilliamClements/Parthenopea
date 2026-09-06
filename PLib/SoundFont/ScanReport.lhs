> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE UnicodeSyntax #-}

ScanReport
William Clements
October 5, 2025

> module PLib.SoundFont.ScanReport ( writeScanReport ) where
>
> import qualified Control.Monad           as CM
> import Data.List ( sortOn )
> import Data.Map.Strict ( Map )
> import qualified Data.Map.Strict         as Map
> import Data.Ord ( Down(Down) )
> import Data.Text ( Text )
> import qualified Data.Text               as T
> import qualified Data.Vector.Strict      as VB
> import Debug.Trace ( traceIO )
> import PLib.Debug
> import PLib.Repro.Emission
> import PLib.SoundFont.BootWork
> import PLib.SoundFont.Directives
> import PLib.SoundFont.Scoring
> import PLib.SoundFont.SFSpec
  
executive =============================================================================================================

> writeScanReport        :: Directives → VB.Vector SFFileBoot → ResultDispositions → IO ()
> writeScanReport dives bootFiles rd
>                                          = do
>   CM.when diagnosticsEnabled             (traceIO $ unwords [fName, show rd])
>
>   -- output all selections to the report file
>   let esSampleSummary                    = summarize rd.preSampleDispos ++ [EndOfLine]
>   let esInstSummary                      = summarize rd.preInstDispos ++ [EndOfLine]
>   let esPreZoneSummary                   = summarize rd.preZoneDispos ++ [EndOfLine]
>   let esSampleScan                       = procMap rd.preSampleDispos ++ [EndOfLine]
>   let esInstScan                         = procMap rd.preInstDispos ++ [EndOfLine]
>   let esPreZoneScan                      = procMap rd.preZoneDispos ++ [EndOfLine]
>   let esTail                             = [EndOfLine, EndOfLine]
>
>   writeReportBySections
>     dives
>     reportScanName
>     ([esSampleSummary, esInstSummary, esPreZoneSummary]
>      ++ if dives.dReportVerbosity.dForScan < (1/3) then [] else [esSampleScan, esInstScan, esPreZoneScan]
>      ++ [esTail])
>   where
>     fName                                = "writeScanReport"
>
>     summarize          :: ∀ r . (SFKeyType r) ⇒ Map r [Scan] → [Emission]
>     summarize sm                         =
>       let
>         hs                               = sortOn (Down . snd) $ Map.toList $ Map.foldr histo Map.empty sm
>
>         histo ss smFold                  = foldr (bump . get) smFold ss
>         bump dispo                       = Map.insertWith (+) dispo 1
>         get trip                         = (trip.sDisposition, trip.sImpact, trip.sFunction)
>
>         emitHisto      :: ((Disposition, Impact, Text), Int) → [Emission]
>         emitHisto ((dispo, impact, function), count)
>                                          =
>           [  emitShowL   count                   16
>            , emitShowL   dispo                   24
>            , emitShowL   impact                  32
>            , ToFieldL    (T.unpack function)     52
>            , EndOfLine]
>       in
>         concatMap emitHisto hs
>
>     procMap            :: ∀ r . (SFKeyType r, Show r) ⇒ Map r [Scan] → [Emission]
>     procMap sm                           = concat $ Map.mapWithKey procKey sm
>
>     procKey            :: ∀ r . (SFKeyType r, Show r) ⇒ r → [Scan] → [Emission]
>     procKey k ssIn                       = if null ssOut
>                                              then []
>                                              else prolog ++ [EndOfLine] ++ concatMap procScan ssIn ++ [EndOfLine]
>       where
>         skipList                         = if dives.dReportVerbosity.dForScan < (1/2)
>                                              then [Accepted, Modified, NoChange]
>                                              else []
>         ssOut                            = filter keep ssIn
>                                              where keep ss = ss.sDisposition `notElem` skipList
>         sffileBoot                       = bootFiles VB.! wfile k
>
>         prolog                           = 
>           [  Unblocked ((T.unpack . T.show) k)
>            , Blanks 5
>            , Unblocked (T.unpack sffileBoot.zFilename)
>            , Blanks 5] ++ kname k sffileBoot.zFileArrays
>
>     procScan           :: Scan → [Emission]
>     procScan scan                    =
>       [  emitShowL scan.sDisposition            24
>        , emitShowL scan.sImpact                 32
>        , ToFieldL (T.unpack scan.sFunction)     52
>        , Unblocked (T.unpack scan.sClue)
>        , EndOfLine]

The End