> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE UnicodeSyntax #-}

RangesReport
William Clements
October 5, 2025

> module PLib.SoundFont.RangesReport (
>          emitSongTime
>        , runUnitTests
>        , skipSong
>        , writeRangesReport ) where
>
> import Control.Lens hiding ( element, strict )
> import qualified Control.Monad           as CM
> import Data.Array.Unboxed ( inRange )
> import Data.Either
> import Data.Map.Strict ( Map )
> import qualified Data.Map.Strict         as Map
> import Data.Maybe
> import Data.Text ( Text )
> import qualified Data.Text               as T
> import qualified Data.Text.IO            as TIO
> import Data.Time
> import Euterpea.Music
> import PLib.Debug
> import PLib.Music.PassageTest ( passageTests )
> import PLib.Music.Siren
> import PLib.Music.SirenWork
> import PLib.Repro.Emission
> import PLib.Repro.EnvelopesTest ( envelopesTests )
> import PLib.Repro.ModulationTest ( modulationTests )
> import PLib.Repro.SmashingTest ( smashingTests )
> import PLib.Repro.SynthesizerTest ( synthesizerTests )
> import PLib.SoundFont.BootTest ( bootTests )
> import PLib.SoundFont.Directives
> import PLib.SoundFont.Scoring
> import PLib.SoundFont.SFSpec
> import PLib.SoundFont.Utility

unit tests ============================================================================================================

> runUnitTests           :: IO ()
> runUnitTests                             = do
>   resultBoot                             ← runTestsQuietly bootTests
>   resultEnvelopes                        ← runTestsQuietly envelopesTests
>   resultModulation                       ← runTestsQuietly modulationTests     
>   resultSmashing                         ← runTestsQuietly smashingTests
>   resultSynthesizer                      ← runTestsQuietly synthesizerTests
>   resultsPassage                         ← runTestsQuietly passageTests
>   let resultDiscrete                     = True -- runTestsQuietly discreteTests
>   let result                             =
>         profess
>           (and [resultSmashing, resultBoot, resultModulation, resultSynthesizer
>               , resultsPassage, resultEnvelopes, resultDiscrete])
>           (T.unwords ["one or more unit tests failed"])
>           True
>   CM.when result (putStr $ reapEmissions [Unblocked "Unit tests completed successfully", EndOfLine])

check all the incoming music for instrument range violations ==========================================================

> writeRangesReport      :: Directives → [Song] → IO ()
> writeRangesReport dives songs            = do
>   CM.when diagnosticsEnabled             (TIO.putStrLn $ T.unwords [fName, "--", T.show $ length songs, "songs"])
>   let ding                               = Map.unionsWith combineShreds (map _shreds songs)
>   let rollup                             =
>         Song "rollup" (foldr ((:+:) . _songMusic) (rest 0) songs) ding []
>   let esAll                              = concatMap doSong songs
>   let esPrefix                           =
>         [ToFieldL "GMKind" 22
>        , ToFieldL "(working range)" 22
>        , ToFieldL "lowest" 8, Blanks 3
>        , ToFieldL "*status" 8
>        , ToFieldR "highest" 8, Blanks 3
>        , ToFieldL "*status" 8
>        , ToFieldL "note count" 15
>        , ToFieldL "alternative" 20, EndOfLine]
>   let esRollup                          = if 1 < length songs
>                                             then doSong rollup
>                                             else []
>   writeReportBySections dives reportRangesName [esPrefix, esAll, esRollup]
>   where
>     fName                                = "writeRangesReport"
>
>     doSong             :: Song → [Emission]
>     doSong song                          =
>       [EndOfLine
>      , ToFieldL (T.unpack (song ^. songName)) 60
>      , ToFieldL (T.unpack $ songTimeAndNoteCount song) 60
>      , EndOfLine, EndOfLine] ++ doMusic (song ^. shreds)
>     doMusic            :: Map GMKind Shred → [Emission]
>     doMusic ding'                        = concatMap (uncurry doGMKind) (Map.assocs ding')
>     doGMKind           :: GMKind → Shred → [Emission]
>     doGMKind gmkind shred                = either doInstrument doPercussion gmkind
>       where
>         lo                               = fst (shred ^. shLowNote)
>         hi                               = fst (shred ^. shHighNote)
>
>         this                             = fromLeft (invokeError fName) gmkind
>         alt                              = findBetterInstrument this (lo, hi)
>         strAlt                           = if isLeft gmkind && (alt /= this) 
>                                              then show alt
>                                              else ""  
>         doInstrument       :: InstrumentName → [Emission]
>         doInstrument kind                =
>           [ToFieldL (T.unpack $ showGM kind) 22
>          , emitShowL (instrumentPitchRange kind) 22
>          , emitShowL (pitch lo) 8, Blanks 3
>          , ToFieldL (indicator lo) 8
>          , emitShowL (pitch hi) 8, Blanks 3
>          , ToFieldL (indicator hi) 8
>          , emitShowL (shred ^. shCount) 10, Blanks 5
>          , ToFieldL strAlt 20, EndOfLine]
>           
>         doPercussion       :: NPInstrumentName → [Emission]
>         doPercussion npi                =
>           [ToFieldL (T.unpack $ showGM npi) 22
>          , emitShowL (pitch npi) 22
>          , Blanks 38
>          , emitShowL (shred ^. shCount) 15, EndOfLine]
>
>         mrange                           =
>           case gmkind of
>             Left iname                   → instrumentAbsPitchRange iname
>             _                            → Nothing
>         indicator p                      = if isNothing mrange || inRange (deJust "range" mrange) p
>                                              then "*in"
>                                              else "*out!!"
>
> songTimeAndNoteCount   :: Song → Text
> songTimeAndNoteCount (Song _ music shreds nms)                =
>   let
>     sec                :: Double         = if null nms
>                                              then (fromRational . dur) music
>                                              else fromRational $ maximum (concat nms) ^. smTime
>     notes              :: Int            = Map.foldr ((+) . _shCount) 0 shreds
>   in
>     T.unwords [T.show $ round (2*sec), "sec,", T.show notes, "notes"]
>
> emitSongTime           :: Double → ZonedTime → ZonedTime → [Emission]
> emitSongTime durS tsStart tsFinish       =
>   [ ToFieldL "song time:"                      15
>   , ToFieldL (T.unpack $ formatSeconds $ approx durS)     15
>   , ToFieldL "render time:"                    15
>   , ToFieldL (T.unpack $ formatDiffTime tsFinish tsStart) 20
>   , ToFieldL "ratio:"                          15
>   , ToFieldL (show ratio)                      25
>   , EndOfLine, EndOfLine]
>   where
>     delta              :: Double
>     delta                                = diffZonedTime tsFinish tsStart
>     ratio                                = if durS == 0
>                                              then 0
>                                              else delta / durS
>
> skipSong               :: [Emission]
> skipSong                                 =  [Unblocked "skipping...", EndOfLine, EndOfLine]

The End