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
> import PLib.Repro.EnvelopesTest ( envelopesTests )
> import PLib.Repro.ModulationTest ( modulationTests )
> import PLib.Repro.SmashingTest ( smashingTests )
> import PLib.Repro.SynthesizerTest ( synthesizerTests )
> import PLib.SoundFont.BootTest ( bootTests )
> import PLib.SoundFont.Directives
> import PLib.SoundFont.Scoring
> import PLib.SoundFont.SFSpec
> import PLib.SoundFont.TabSection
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
>   CM.when result                        ((TIO.putStr . renderTab . runSteps) steps)
>   where
>     steps                                =
>       [  Row "#stuff"
>        , Unblocked "Unit tests completed successfully"]

check all the incoming music for instrument range violations ==========================================================

> writeRangesReport      :: Directives → [Song] → IO ()
> writeRangesReport dives songs            = do
>   CM.when diagnosticsEnabled             (TIO.putStrLn $ T.unwords [fName, "--", T.show $ length songs, "songs"])
>   let ding                               = Map.unionsWith combineShreds (map _shreds songs)
>   let rollup                             =
>         Song "rollup" (foldr ((:+:) . _songMusic) (rest 0) songs) ding []
>   let esAll                              = concatMap doSong songs
>   let esPrefix                           = runSteps
>         [  Row "#stuff"
>          , CaptionL 22 "GMKind"
>          , CaptionL 22 "(working range)"
>          , CaptionL 8 "lowest"
>          , Blanks 3
>          , CaptionL 8 "*status"
>          , CaptionR 8 "highest"
>          , Blanks 3
>          , CaptionL 8 "*status"
>          , CaptionL 15 "note count"
>          , CaptionL 20 "alternative"
>          , Row "#white space"]
>   let esRollup                          = if 1 < length songs
>                                             then doSong rollup
>                                             else [defTab]
>   writeReportByTabSections dives reportRangesName ([esPrefix] ++ esAll ++ esRollup)
>   where
>     fName                                = "writeRangesReport"
>
>     doSong             :: Song → [TabSection]
>     doSong song                          =
>       runSteps
>         [  Row "#song"
>          , CaptionL 75 (song ^. songName)
>          , CaptionL 60 (songTimeAndNoteCount song)
>          , Row "#white space"] : [doMusic (song ^. shreds)]
>     doMusic            :: Map GMKind Shred → TabSection
>     doMusic ding'                        =  runSteps $ concatMap (uncurry doGMKind) (Map.assocs ding')
>     doGMKind           :: GMKind → Shred → [TabStep]
>     doGMKind gmkind shred                = either doInstrument doPercussion gmkind
>       where
>         lo                               = fst (shred ^. shLowNote)
>         hi                               = fst (shred ^. shHighNote)
>
>         this                             = fromLeft (invokeError fName) gmkind
>         alt                              = findBetterInstrument this (lo, hi)
>         strAlt                           = if isLeft gmkind && (alt /= this) 
>                                              then T.show alt
>                                              else ""  
>         doInstrument       :: InstrumentName → [TabStep]
>         doInstrument kind                =
>           [  Row "#stuff"
>            , CaptionL 22 (showGM kind)
>            , CaptionL 22 (T.show (instrumentPitchRange kind))
>            , CaptionL 8 (T.show (pitch lo))
>            , Blanks 3
>            , CaptionL 8 (indicator lo)
>            , CaptionL 8 (T.show (pitch hi))
>            , Blanks 3
>            , CaptionL 8 (indicator hi)
>            , CaptionL 10 (T.show (shred ^. shCount))
>            , Blanks 5
>            , CaptionL 20 strAlt]
>           
>         doPercussion       :: NPInstrumentName → [TabStep]
>         doPercussion npi                =
>           [  Row "#stuff"
>            , CaptionL 22 (showGM npi)
>            , CaptionL 22 (T.show (pitch npi))
>            , Blanks 38
>            , CaptionL 15 (T.show (shred ^. shCount)) ]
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
>     sec                :: Rational       = if null nms
>                                              then dur music
>                                              else maximum (concat nms) ^. smTime
>     notes              :: Int            = Map.foldr ((+) . _shCount) 0 shreds
>   in
>     T.unwords [formatSeconds (2*sec), "= song time", T.show notes, "= note count"]
>
> emitSongTime           :: Double → ZonedTime → ZonedTime → TabSection
> emitSongTime durS tsStart tsFinish       = runSteps
>   [  Row "#song time"
>    , CaptionL 15 "song time:"
>    , CaptionL 15 (formatSeconds $ approx durS)
>    , CaptionL 15 "render time:"
>    , CaptionL 20 (formatDiffTime tsFinish tsStart)
>    , CaptionL 15 "ratio:"
>    , CaptionL 25 (T.show ratio)
>    , Row "#white space"]
>   where
>     delta              :: Double
>     delta                                = diffZonedTime tsFinish tsStart
>     ratio                                = if durS == 0
>                                              then 0
>                                              else delta / durS
>
> skipSong               :: TabSection
> skipSong                                 =
>   runSteps [  Row "#skip"
>               , Unblocked "skipping..."
>               , Row "#white space"]

The End