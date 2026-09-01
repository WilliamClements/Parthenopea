> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE ScopedTypeVariables #-}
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
> import qualified Data.Bifunctor          as BF
> import Data.Either
> import qualified Data.IntMap.Strict      as IntMap
> import Data.List
> import qualified Data.Map.Strict         as Map
> import Data.Maybe
> import Data.Ord ( Down(Down) )
> import qualified Data.Text               as T
> import qualified Data.Text.IO            as TIO
> import Data.Time ( getZonedTime )
> import qualified Data.Vector.Strict      as VB
> import Euterpea.IO.Audio.IO ( outFile, outFileNorm )
> import Euterpea.Music ( InstrumentName )
> import PLib.Music.Siren
> import PLib.Music.SirenWork
> import PLib.Repro.Emission
> import PLib.Repro.Render2 ( renderSF2 )
> import PLib.Repro.RenderMidi
> import PLib.SoundFont.Boot
> import PLib.SoundFont.Directives
> import PLib.SoundFont.PassageReport
> import PLib.SoundFont.RangesReport
> import PLib.SoundFont.ScanReport ( writeScanReport )
> import PLib.SoundFont.Runtime
> import PLib.SoundFont.Scoring
> import PLib.SoundFont.SFSpec
> import PLib.SoundFont.TournamentReport ( printChoices, writeTournamentReport )
> import PLib.SoundFont.Utility
> import qualified System.FilePattern.Directory
>                                          as FP

Implement PCommand ====================================================================================================

> pCommand               :: IO ()          = batchProcessor defDirectives []
>
> batchProcessor dives isongs              = do
>   timeThen                               ← getZonedTime
>   reap $ openingRemarks timeThen
>   CM.unless (okDirectives dives)         (error $ unwords[fName, "garbage in Directives", show dives])
>
>   mids                                   ← FP.getDirectoryFilesIgnoreSlow "." ["*.mid", "*.midi", "*.MID", "*.MIDI"] []
>   sf2s                                   ← FP.getDirectoryFilesIgnoreSlow "." ["*.sf2", "*.SF2"] []
>   reap [shareIntention mids sf2s, EndOfLine]
>
>   proceed dives isongs mids sf2s
>
>   timeNow                                ← getZonedTime
>   reap $ closingRemarks timeNow timeThen
>   where
>     fName                                = "batchProcessor"
>
>     shareIntention     :: [FilePath] → [FilePath] → Emission
>     shareIntention ms ss
>       | null ms && null isongs && null ss
>                                          = Unblocked "no *.mid or *.sf2 files found: nothing to do"
>       | null ss                          = Unblocked "no *.sf2 files found: proceeding to survey mids"
>       | null ms && null isongs           = Unblocked "no *.mid files found: proceeding to survey sf2s"
>       | otherwise                        = Unblocked "proceeding to render mids by sf2s"
>
> proceed                :: Directives → [Song] → [FilePath] → [FilePath] → IO ()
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
>        CM.unless (null sf2s) (reap [Unblocked $ unwords ["surveySoundFonts"], EndOfLine])
>
>        renderAll dives songs sf2s)
>   where
>     verbo                                = dives.dReportVerbosity
>
> renderAll              :: Directives → [Song] → [FilePath] → IO ()
> renderAll dives songs sf2s               = do
>   let ding                               = Map.unionsWith combineShreds (map _shreds songs)
>   let rost                               = identifyRoster ding songs
>   extraction                             ← CM.zipWithM openSoundFontFile [0..] sf2s
>   CM.unless (null extraction)
>     (do
>       let vFilesBoot                     = VB.fromList extraction
>       runt                               ← buildRuntime dives rost vFilesBoot
>       -- here's the heart of the coconut
>       mapM_ (renderSong runt) songs)
>   where
>     identifyRoster ding songs            = if not defDirectives.narrowRosterForBoot || null songs
>                                              then allKinds
>                                              else partitionEithers (Map.keys ding)
>
> buildRuntime           :: Directives → ([InstrumentName], [NPInstrumentName]) → VB.Vector SFFileBoot → IO SFRuntime
> buildRuntime dives rost vFilesBoot_      = do
>   (vFilesBoot, FileSurvey _ insts matches rd)
>                                          ← surveyInstruments dives rost vFilesBoot_
>
>   (candI, candP)                         ← proposeCandidates dives rost (VB.map zPreZonesBoot vFilesBoot)
>                                                                insts matches
>   let (sortedI, sortedP)                 = BF.bimap
>                                              (Map.map (sortOn (Down . pScore . pArtifactGrade)))
>                                              (Map.map (sortOn (Down . pScore . pArtifactGrade)))
>                                              (candI, candP)
>
>   CM.when (dives.dReportVerbosity.dForTournament > 0)     (writeTournamentReport dives vFilesBoot (sortedI, sortedP))
>   ((wonI, wonP), rd')                    ← establishWinners rost (sortedI, sortedP) rd
>   CM.when (dives.dReportVerbosity.dForScan > 0)           (writeScanReport dives vFilesBoot rd')
>
>   prepareRuntime dives rost vFilesBoot insts (wonI, wonP)
>
> renderSong             :: SFRuntime → Song → IO ()
> renderSong (SFRuntime dives _ choices _ imap) (Song name music shreds nms)
>                                          = do
>   tsStart                                ← getZonedTime
>   reap [Unblocked $ unwords ["renderSong", T.unpack name], EndOfLine]
>
>   let (is, ps)                           = partitionEithers $ Map.keys shreds
>   let (esI, esP)                         = printChoices choices is ps
>   reap (concatMap snd esI ++ concatMap snd esP)
>     -- render song only if all OK
>   if all fst esI && all fst esP
>     then do
>       durS             :: Double         ← if null nms
>                                              then reMusic
>                                              else reMidi
>       tsFinish                           ← getZonedTime
>       reap $ emitSongTime durS tsStart tsFinish
>     else
>       reap skipSong
>   return ()
>   where
>     reMusic                              = do
>       let (durS, sf)                     = renderSF2 music imap
>       TIO.putStrLn $ T.unwords ["reMusic durS", T.show durS]
>       if dives.synthSwitches.normalizingOutput
>         then outFileNorm (T.unpack name ++ ".wav") durS sf
>         else outFile (T.unpack name ++ ".wav") durS sf
>       return durS
>     reMidi                               = do
>       (durS, vecDD)                      ← renderMidi nms imap
>       TIO.putStrLn $ T.unwords ["reMidi durS", T.show durS]
>       outputVecToWav dives.synthSwitches.normalizingOutput (T.unpack name) vecDD
>       return durS
>
> openSoundFontFile      :: Int → FilePath → IO SFFileBoot
> openSoundFontFile wFile filename         = do
>   reap [Unblocked (unwords [show wFile, filename]), EndOfLine]
>   result                                 ← F.importFile filename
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
>                  (T.pack filename)
>                  boota 
>                  IntMap.empty 
>                  samplea

Use this in PLib repl =================================================================================================

> testSonglet            :: IO ()
> testSonglet                              = do
>   song                                   ← captureSong $ Song "songlet" songlet Map.empty []
>   sf2s                                   ← FP.getDirectoryFilesIgnoreSlow "." ["*.sf2", "*.SF2"] []
>   renderAll defDirectives{dReportVerbosity = allOff} (singleton song) sf2s

The End