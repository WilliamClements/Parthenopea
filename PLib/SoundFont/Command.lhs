> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE ScopedTypeVariables #-}
> {-# LANGUAGE UnicodeSyntax #-}

Command
William Clements
June 16, 2025

> module PLib.SoundFont.Command (
>           pCommand
>         , batchProcessor ) where
>
> import qualified Codec.Midi              as M
> import qualified Codec.Wav               as W
> import qualified Codec.SoundFont         as F
> import qualified Control.Monad           as CM
> import Data.Audio                        as A
> import Data.Array.Unboxed
> import qualified Data.Bifunctor          as BF
> import Data.Either
> import Data.Int
> import qualified Data.IntMap.Strict      as IntMap
> import Data.List
> import qualified Data.Map.Strict         as Map
> import Data.Ord ( Down(Down) )
> import Data.Time ( getZonedTime )
> import qualified Data.Vector.Strict      as VB
> import qualified Data.Vector.Unboxed     as VU
> import Euterpea.IO.Audio.IO ( outFile, outFileNorm )
> import Euterpea.IO.Audio.Types
> import Euterpea.Music ( InstrumentName, PercussionSound )
> import PLib.Music.Siren
> import PLib.Repro.Emission
> import PLib.Repro.Render2 ( renderSF2 )
> import PLib.SoundFont.Boot
> import PLib.SoundFont.Directives
> import PLib.Music.RenderMidi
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

> pCommand               :: IO ()
> pCommand                                 = do
>   batchProcessor defDirectives []
>
> batchProcessor         :: Directives → [Song] → IO ()
> batchProcessor dives isongs              = do
>   timeThen                               ← getZonedTime
>   putStr $ reapEmissions $ openingRemarks timeThen
>   CM.unless (okDirectives dives)         (error $ unwords[fName, "garbage in Directives", show dives])
>
>   mids                                   ← FP.getDirectoryFilesIgnoreSlow "." ["*.mid", "*.midi"] []
>   sf2s                                   ← FP.getDirectoryFilesIgnoreSlow "." ["*.sf2"] []
>   putStr $ reapEmissions [shareIntention mids sf2s, EndOfLine]
>
>   proceed dives isongs mids sf2s
>
>   timeNow                                ← getZonedTime
>   putStr $ reapEmissions $ closingRemarks timeNow timeThen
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
>   msongs                                 ← mapM (convertFromMidi dives.useMonsterMidi) mids
>   songs                                  ← mapM captureSong (isongs ++ msongs)
>   let nSongs                             = length songs
>
>   CM.when (20 < nSongs && not (null sf2s)) runUnitTests
>
>   let ding                               = Map.unionsWith combineShreds (map shreds songs)
>   CM.when (verbo.dForPassage > 0 && 0 < nSongs) (writePassageReport dives songs)
>   CM.when (verbo.dForRanges > 0 && 0 < nSongs) (writeRangesReport dives songs ding)
>
>   rost                                   ← identifyRoster ding songs
>
>   CM.unless (null sf2s)
>             (putStr $ reapEmissions [Unblocked $ unwords ["surveySoundFonts"], EndOfLine])
>   extraction                             ← CM.zipWithM openSoundFontFile [0..] sf2s
>   let vFilesBoot                         = VB.fromList extraction
>   if VB.null vFilesBoot
>     then return ()
>     else do
>       putStrLn "extracted!"
>       runt                               ← buildRuntime dives rost vFilesBoot
>       -- here's the heart of the coconut
>       mapM_ (renderSong runt) songs
>   where
>     captureSong (Song name music _ midiEither)    = do
>       ding                               ← shredMusic music
>       return $ Song name music ding midiEither
>     identifyRoster ding songs            = return $ if dives.narrowRosterForBoot || null songs -- WOX
>                                                       then allKinds
>                                                       else partitionEithers (Map.keys ding)
>     verbo                                = dives.dReportVerbosity
>
> buildRuntime           :: Directives → ([InstrumentName], [PercussionSound]) → VB.Vector SFFileBoot → IO SFRuntime
> buildRuntime dives rost vFilesBoot_      = do
>   putStrLn fName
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
>   CM.when (verbo.dForTournament > 0)     (writeTournamentReport dives vFilesBoot (sortedI, sortedP))
>   ((wonI, wonP), rd')                    ← establishWinners rost (sortedI, sortedP) rd
>   CM.when (verbo.dForScan > 0)           (writeScanReport dives verbo.dForScan vFilesBoot rd')
>   runt                                   ← prepareRuntime dives rost vFilesBoot insts (wonI, wonP)
>   return runt{zWinners = (wonI, wonP)}
>   where
>     fName                                = "buildRuntime"
>
>     verbo                                = dives.dReportVerbosity
>
> renderSong             :: SFRuntime → Song → IO ()
> renderSong (SFRuntime dives _ choices _ imap) (Song name music shreds emidi)
>                                          = do
>   tsStart                                ← getZonedTime
>   putStr $ reapEmissions [Unblocked $ unwords ["renderSong", name], EndOfLine]
>
>   let (is, ps)                           = partitionEithers $ Map.keys shreds
>   let (esI, esP)                         = printChoices choices is ps
>   putStr $ reapEmissions (concatMap snd esI ++ concatMap snd esP)
>     -- render song only if all OK
>   if all fst esI && all fst esP
>     then do
>       durS             :: Double         ← renderEither emidi
>       putStrLn $ unwords ["renderSong", name, "duration", show durS]
>       tsFinish                           ← getZonedTime
>       putStr $ reapEmissions $ emitSongTime durS tsStart tsFinish
>     else
>       putStr $ reapEmissions skipSong
>   return ()
>   where
>     renderEither       :: Either String M.Midi → IO Double
>     renderEMusic       :: String → IO Double
>     renderEMidi        :: M.Midi → IO Double
>
>     renderEither                         = either renderEMusic renderEMidi
>
>     renderEMusic str                     = do
>       if (not . null) str
>         then error str
>       else do
>         let (durS, sf)                   = renderSF2 music imap
>         if dives.synthSwitches.normalizingOutput
>           then outFileNorm (name ++ ".wav") durS sf
>           else outFile (name ++ ".wav") durS sf
>         return durS
>
>     renderEMidi midi                     = do
>       (durS, vec)                        ← renderMidi name midi imap
>
>       let vlist                          = VU.toList vec
>       let vlist'                         = concatMap collapse vlist
>       let dat          :: [Int32]        = map (fromSample . (*0.999)) vlist'
>                        -- WOX (f (toSamples durS sf)) :: [Int32]
>                    -- multiply by 0.999 to avoid wraparound at 1.0
>       let array                          = listArray (0, numSamples durS - 1) dat
>       let aud = Audio { sampleRate       = srI,
>                          channelNumber   = numChannels,
>                          sampleData      = array }
>       W.exportFile (name ++ ".wav") aud
>       return durS
>       where
>         srI            :: Int            = 44_100
>         srD            :: Double         = 44_100
>         numChannels                      = 2
>         numSamples durS                  = truncate (durS * srD) * numChannels
>
> openSoundFontFile      :: Int → FilePath → IO SFFileBoot
> openSoundFontFile wFile filename         = do
>   putStr $ reapEmissions [Unblocked (unwords [show wFile, filename]), EndOfLine]
>   result                                 ← F.importFile filename
>   case result of
>     Left s                               →
>       error $ unwords ["openSoundFontFile", "decoding error", s, show filename]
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

The End