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
> import qualified Data.Vector.Strict      as VB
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
>       [  Row Clear
>        , Unblocked "Unit tests completed successfully"]

check all the incoming music for instrument range violations ==========================================================

Main legends for Ranges report ========================================================================================

*Example* entry from Ranges report ====================================================================================

Horace                                                                     
     songTime       noteCount      
     00:08:28       10840          
GMKind                (working range)       lowest     loStatus   highest   hiStatus  noteCount      alternative         

AcousticGrandPiano    Just ((A,0),(C,8))    (C,2)      *in          (G,5)   *in       3570           Cello               
BrightAcousticPiano   Just ((A,0),(C,8))    (Gs,3)     *in          (F,6)   *in       876            SopranoSax          
AcousticBass          Just ((E,1),(C,8))    (C,1)      *out!!       (C,2)   *in       1014           Contrabass          
Trumpet               Just ((E,3),(C,6))    (Fs,3)     *in         (Cs,5)   *in       444            Banjo               
TenorSax              Just ((Af,2),(F,5))   (Fs,3)     *in         (Cs,5)   *in       440            Banjo               
BassDrum1(p36)        36                                                              716            
LowFloorTom(p41)      41                                                              34             

> nameLegend             :: TabSection     = runSteps "ranges"
>   [  Row Clear
>    , CaptionL 75 "name"
>    , Row Clear]
>
> statsLegend            :: TabSection     = runSteps "stats"
>    [ Row Clear
>    , Blanks 5
>    , CaptionL 15 "songTime"
>    , CaptionL 15 "noteCount"]
>
> shredLegend            :: TabSection     = runSteps "shreds"
>   [  Row Clear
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
>   let esAll            :: [Either TabSection TabGroup]
>                                          = concatMap doSong songs
>   let rollup                             =
>         Song "rollup" (foldr ((:+:) . _songMusic) (rest 0) songs) ding []
>   let esRollup                           = if 1 < length songs
>                                              then doSong rollup
>                                              else []
>   writeReportByTabSections dives reportRangesName tsStarted (VB.fromList (esAll ++ esRollup))
>   where
>     fName                                = "writeRangesReport"
>
>     doSong             :: Song → [Either TabSection TabGroup]
>     doSong song                          =
>       let
>         (sec, notes)                     = songTimeAndNoteCount song
>         songTab        :: TabSection
>         shredTabs      :: [TabSection]
>         songTab                          = runSteps (song ^. songName)
>           [  Row Clear
>            , Under nameLegend "name"                (song ^. songName)
>            , Row Clear
>            , Recaption statsLegend "songTime"
>            , Recaption statsLegend "noteCount"
>            , Row Clear
>            , Under statsLegend "songTime"           (formatSeconds (2*sec))
>            , Under statsLegend "noteCount"          (T.show notes)
>            , Row Clear
>            , Recaption shredLegend "GMKind"
>            , Recaption shredLegend "(working range)"
>            , Recaption shredLegend "lowest"
>            , Recaption shredLegend "loStatus"
>            , Recaption shredLegend "highest"
>            , Recaption shredLegend "hiStatus"
>            , Recaption shredLegend "noteCount"
>            , Recaption shredLegend "alternative"]
>         shredTabs                        = map (uncurry doGMKind) (Map.assocs (song ^. shreds))
>       in
>         [Left songTab, Right (TabGroup "shred" (VB.fromList shredTabs))]
>
>     doGMKind           :: GMKind → Shred → TabSection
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
>         doInstrument kind                = runSteps "doInstrument"
>           [  Row Clear
>            , Under shredLegend "GMKind"             (showGM kind)
>            , Under shredLegend "(working range)"    (T.show (instrumentPitchRange kind))
>            , Under shredLegend "lowest"             (T.show (pitch lo))
>            , Under shredLegend "loStatus"           (indicator lo)
>            , Under shredLegend "highest"            (T.show (pitch hi))
>            , Under shredLegend "hiStatus"           (indicator hi)
>            , Under shredLegend "noteCount"          (T.show (shred ^. shCount))
>            , Under shredLegend "alternative"        strAlt]
>           
>         doPercussion npi                = runSteps "doPercussion"
>           [  Row Clear
>            , Under shredLegend "GMKind"             (showNPI npi)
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
>   [  Row Clear
>    , CaptionL 15 "song time:"
>    , CaptionL 15 (formatSeconds $ approx durS)
>    , CaptionL 15 "render time:"
>    , CaptionL 20 (formatDiffZonedTime tsFinish tsStart)
>    , CaptionL 15 "ratio:"
>    , CaptionL 25 (T.show ratio)
>    , Row Clear]
>   where
>     delta              :: Double
>     delta                                = diffZonedTime tsFinish tsStart
>     ratio                                = if durS == 0
>                                              then 0
>                                              else delta / durS
>
> skipSong               :: TabSection
> skipSong                                 = runSteps "skip"
>   [  Row Clear
>    , Unblocked "skipping..."
>    , Row Clear]

The End