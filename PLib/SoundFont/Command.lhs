> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE UnicodeSyntax #-}

Command
William Clements
June 16, 2025

> module PLib.SoundFont.Command (
>           pCommand
>         , batchProcessor ) where
>
> import qualified Codec.SoundFont         as F
> import qualified Control.Monad           as CM
> import Data.Either
> import qualified Data.IntMap.Strict      as IntMap
> import Data.List
> import qualified Data.Map.Strict         as Map
> import Data.Maybe
> import Data.Text ( Text )
> import qualified Data.Text               as T
> import qualified Data.Text.IO            as TIO
> import Data.Time ( getCurrentTime, getZonedTime )
> import qualified Data.Vector.Strict      as VB
> import Euterpea.IO.Audio.IO ( outFile, outFileNorm )
> import PLib.Music.Siren
> import PLib.Music.SirenWork
> import PLib.Repro.Render2 ( renderSF2 )
> import PLib.Repro.RenderMidi ( outputVecToWav, renderMidi )
> import PLib.SoundFont.BootWork
> import PLib.SoundFont.Directives
> import PLib.SoundFont.PassageReport
> import PLib.SoundFont.RangesReport
> import PLib.SoundFont.Runtime
> import PLib.SoundFont.SFSpec
> import PLib.SoundFont.TabSection
> import PLib.SoundFont.TournamentReport ( printChoices )
> import PLib.SoundFont.Utility
> import qualified System.FilePattern.Directory
>                                          as FP

Implement PCommand ====================================================================================================
The next layer down is the Runtime

> pCommand               :: IO ()          = batchProcessor defDirectives []
>
> batchProcessor dives isongs              = do
>   timeThen                               ← getZonedTime
>   (TIO.putStr . renderTab . openingRemarks) timeThen
>   CM.unless (okDirectives dives)         (error $ unwords[fName, "garbage in Directives", show dives])
>
>   mids_                                  ← FP.getDirectoryFilesIgnoreSlow "." ["*.mid", "*.midi", "*.MID", "*.MIDI"] []
>   sf2s_                                  ← FP.getDirectoryFilesIgnoreSlow "." ["*.sf2", "*.SF2"] []
>   let mids                               = map T.pack mids_
>   let sf2s                               = map T.pack sf2s_
>   TIO.putStrLn $ shareIntention mids sf2s
>
>   proceed dives isongs mids sf2s
>
>   timeNow                                ← getZonedTime
>   (TIO.putStr . renderTab . closingRemarks timeNow) timeThen
>   return ()
>   where
>     fName                                = "batchProcessor"
>
>     shareIntention     :: [Text] → [Text] → Text
>     shareIntention ms ss
>       | null ms && null isongs && null ss
>                                          = "no *.mid or *.sf2 files found: nothing to do"
>       | null ss                          = "no *.sf2 files found: proceeding to survey mids"
>       | null ms && null isongs           = "no *.mid files found: proceeding to survey sf2s"
>       | otherwise                        = "proceeding to render mids by sf2s"
>
> proceed                :: Directives → [Song] → [Text] → [Text] → IO ()
> proceed dives isongs mids sf2s           = do
>   msongs_                                ← mapM convertFromMidi mids
>   let msongs                             = mapMaybe checkMidiSong msongs_
>   let nSkipped                           = length msongs_ - length msongs
>   CM.when
>     (nSkipped > 0)
>     (TIO.putStrLn $ T.unwords [T.show nSkipped, "midi(s) skipped for errors"])
>   let allSongs                           = isongs ++ msongs
>   CM.unless (null allSongs)
>     (do
>        songs                             ← mapM captureSong allSongs
>        let nLen                          = length songs
>
>        CM.when (20 < nLen && not (null sf2s)) runUnitTests
>
>        CM.when (verbo.dForPassage > 0 && 0 < nLen) (writePassageReport dives songs)
>        CM.when (verbo.dForRanges > 0 && 0 < nLen) (writeRangesReport dives songs)
>
>        TIO.putStrLn "surveySoundFonts"
>
>        renderSongs dives songs sf2s)
>   where
>     verbo                                = dives.dReportVerbosity
>
> renderSongs            :: Directives → [Song] → [Text] → IO ()
> renderSongs dives songs sf2s             = do
>   let ding                               = Map.unionsWith combineShreds (map _shreds songs)
>   let rost                               = identifyRoster ding songs
>   extraction                             ← CM.zipWithM (openSoundFontFile dives) [0..] sf2s
>   CM.unless (null extraction)
>     (do
>       let vFilesBoot                     = VB.fromList extraction
>       runt             :: SFRuntime      ← buildRuntime dives rost vFilesBoot
>       -- here's the heart of the coconut
>       mapM_ (renderSong runt) songs)
>   where
>     identifyRoster ding songs            = if not dives.narrowRosterForBoot || null songs
>                                              then allKinds
>                                              else partitionEithers (Map.keys ding)
>
> banner                 :: TabSection
> banner                                   = runSteps "banner"
>   [  Row Clear
>    , CaptionL 80 "renderSong"]
>
> showSong               :: Text → TabSection
> showSong name                            = runSteps "name"
>   [  Row Clear
>    , Under banner "renderSong" name]
>
> renderSong             :: SFRuntime → Song → IO ()
> renderSong (SFRuntime dives _ choices _ imap) (Song name music shreds nms)
>                                          = do
>   tsStart                                ← getZonedTime
>
>   TIO.putStr $ renderTab $ showSong name
>
>   let (is, ps)                           = partitionEithers $ Map.keys shreds
>   let (esI, esP)                         = printChoices choices is ps
>   let tAll             :: TabGroup       = TabGroup "tAll" (VB.fromList (map snd esI ++ map snd esP))
>
>   TIO.putStr $ renderTabGroup tAll
>
>   -- render song only if all OK
>   if all fst esI && all fst esP
>     then do
>       durS             :: Double         ← if null nms
>                                              then reMusic
>                                              else reMidi
>       tsFinish                           ← getZonedTime
>       TIO.putStr $ renderTab $ emitSongTime durS tsFinish tsStart
>       return ()
>     else
>       (TIO.putStr . renderTab) skipSong
>   return ()
>   where
>     reMusic                              = do
>       let (durS, sf)                     = renderSF2 imap music
>       if dives.synthSwitches.normalizingOutput
>         then outFileNorm (T.unpack name ++ ".wav") durS sf
>         else outFile (T.unpack name ++ ".wav") durS sf
>       return durS
>     reMidi                               = do
>       (durS, vecDD)                      ← renderMidi imap nms
>       outputVecToWav dives name vecDD
>       return durS
>
> announceLegend         :: TabSection     = runSteps "announceLegend"
>   [  Row Clear
>    , CaptionL 10 "file#"
>    , CaptionL 24 "delta"
>    , CaptionL 80 "filename"]
> openSoundFontFile      :: Directives → Int → Text → IO SFFileBoot
> openSoundFontFile dives wFile filename   = do
>   result                                 ← F.importFile $ T.unpack filename
>   utcNow                                 ← getCurrentTime
>   let announce         :: TabSection     = runSteps "announce" 
>         [  Row Clear
>          , Under announceLegend "file#"    (T.show wFile)
>          , Under announceLegend "delta"    (formatDiffUTCTime utcNow dives.inception)
>          , Under announceLegend "filename" filename]
>   TIO.putStr $ renderTab announce
>   case result of
>     Left s                               →
>       invokeError $ T.unwords ["openSoundFontFile", "decoding error", T.pack s, T.show filename]
>     Right soundFont                      → do
>       let pdata                          = F.pdta soundFont
>       let sdata                          = F.sdta soundFont
>       let boota                          =
>             FileArrays
>               (F.insts pdata) (F.ibags pdata)
>               (F.igens pdata) (F.imods pdata)
>               (F.shdrs pdata)
>       let samplea                        = SampleArrays (F.smpl  sdata) (F.sm24  sdata)
>       return $ SFFileBoot 
>                  wFile 
>                  filename
>                  boota 
>                  IntMap.empty 
>                  samplea

Use this in PLib repl =================================================================================================

> testSonglet            :: IO ()
> testSonglet                              = do
>   song                                   ← captureSong $ Song "songlet" songlet Map.empty []
>   sf2s_                                  ← FP.getDirectoryFilesIgnoreSlow "." ["*.sf2", "*.SF2"] []
>   let sf2s                               = map T.pack sf2s_
>   renderSongs defDirectives{dReportVerbosity = allOff} (singleton song) sf2s

The End