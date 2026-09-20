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
>   CM.when result                        ((TIO.putStr . renderTab . runSteps "remark") steps)
>   where
>     steps                                =
>       [  Row "#stuff"
>        , Unblocked "Unit tests completed successfully"]

check all the incoming music for instrument range violations ==========================================================

> nameLegend             :: TabSection     = runSteps "ranges"
>   [  Row "#legend"
>    , CaptionL 75 "name"
>    , Row "#white space"]
>
> statsLegend            :: TabSection     = runSteps "stats"
>    [ Row "#legend"
>    , CaptionL 15 "songTime"
>    , CaptionL 15 "noteCount"]
>
> shredLegend            :: TabSection     = runSteps "shreds"
>   [  Row "#legend"
>    , CaptionL 22 "GMKind"
>    , CaptionL 22 "(working range)"
>    , CaptionL 8 "lowest"
>    , Blanks 3
>    , CaptionL 10 "loStatus"
>    , CaptionR 8 "highest"
>    , Blanks 3
>    , CaptionL 10 "hiStatus"
>    , CaptionL 15 "noteCount"
>    , CaptionL 20 "alternative"]
>
> writeRangesReport      :: Directives → [Song] → IO ()
> writeRangesReport dives songs            = do
>   tsStarted                              ← getZonedTime
>   let ding             :: Map GMKind Shred
>                                          = Map.unionsWith combineShreds (map _shreds songs)
>   let esAll            :: [TabSection]   = concatMap doSong songs
>   let rollup                             =
>         Song "rollup" (foldr ((:+:) . _songMusic) (rest 0) songs) ding []
>   let esRollup                           = if 1 < length songs
>                                              then doSong rollup
>                                              else [defTab]
>   writeReportByTabSections dives reportRangesName tsStarted ( esAll ++ esRollup )
>   where
>     fName                                = "writeRangesReport"
>
>     doSong             :: Song → [TabSection]
>     doSong song                          =
>       let
>         (sec, notes)                     = songTimeAndNoteCount song
>         songSteps, shredSteps
>                        :: [TabStep] 
>         songSteps                        =
>           [  Row "#stuff"
>            , Under nameLegend "name"                (song ^. songName)
>            , Row "#recaption"
>            , Recaption statsLegend "songTime"
>            , Recaption statsLegend "noteCount"
>            , Row "#stuff"
>            , Under statsLegend "songTime"           (formatSeconds (2*sec))
>            , Under statsLegend "noteCount"          (T.show notes)
>            , Row "#stuff"
>            , Recaption shredLegend "GMKind"
>            , Recaption shredLegend "(working range)"
>            , Recaption shredLegend "lowest"
>            , Recaption shredLegend "loStatus"
>            , Recaption shredLegend "highest"
>            , Recaption shredLegend "hiStatus"
>            , Recaption shredLegend "noteCount"
>            , Recaption shredLegend "alternative"]
>         shredSteps                       = concatMap (uncurry doGMKind) (Map.assocs (song ^. shreds))
>       in
>         [runSteps "song" (songSteps ++ shredSteps)]
>
>     doGMKind           :: GMKind → Shred → [TabStep]
>     doGMKind gmkind shred                = either doInstrument doPercussion gmkind
>       where
>         lo                               = fst (shred ^. shLowNote)
>         hi                               = fst (shred ^. shHighNote)
>
>         this                             = fromLeft
>                                              (invokeError $ T.unwords [fName, "wrong kind"])
>                                              gmkind
>         alt                              = findBetterInstrument this (lo, hi)
>         strAlt                           = if isLeft gmkind && (alt /= this) 
>                                              then T.show alt
>                                              else ""  
>         doInstrument       :: InstrumentName → [TabStep]
>         doInstrument kind                =
>           [  Row "#stuff"
>            , Under shredLegend "GMKind"             (showGM kind)
>            , Under shredLegend "(working range)"    (T.show (instrumentPitchRange kind))
>            , Under shredLegend "lowest"             (T.show (pitch lo))
>            , Under shredLegend "loStatus"           (indicator lo)
>            , Under shredLegend "highest"            (T.show (pitch hi))
>            , Under shredLegend "hiStatus"           (indicator hi)
>            , Under shredLegend "noteCount"          (T.show (shred ^. shCount))
>            , Under shredLegend "alternative"        strAlt]
>           
>         doPercussion       :: NPInstrumentName → [TabStep]
>         doPercussion npi                =
>           [  Row "#stuff"
>            , Under shredLegend "GMKind"             (showGM npi)
>            , Under shredLegend "(working range)"    (T.show (fromEnum npi))
>            , Under shredLegend "noteCount"          (T.show (shred ^. shCount)) ]
>
>         mrange                           =
>           case gmkind of
>             Left iname                   → instrumentAbsPitchRange iname
>             _                            → Nothing
>         indicator p                      = if isNothing mrange || inRange (deJust "range" mrange) p
>                                              then "*in"
>                                              else "*out!!"
>
> songTimeAndNoteCount   :: Song → (Rational, Int)
> songTimeAndNoteCount (Song _ music shreds nms)
>                                          = (sec, notes)
>   where
>     sec                :: Rational       = if null nms
>                                              then dur music
>                                              else maximum (concat nms) ^. smTime
>     notes              :: Int            = Map.foldr ((+) . _shCount) 0 shreds
>
> emitSongTime           :: Double → ZonedTime → ZonedTime → TabSection
> emitSongTime durS tsFinish tsStart       = runSteps "song time"
>   [  Row "#legend"
>    , CaptionL 15 "song time:"
>    , CaptionL 15 (formatSeconds $ approx durS)
>    , CaptionL 15 "render time:"
>    , CaptionL 20 (formatDiffZonedTime tsFinish tsStart)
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
> skipSong                                 = runSteps "skip"
>   [  Row "#skip"
>    , Unblocked "skipping..."
>    , Row "#white space"]

The End