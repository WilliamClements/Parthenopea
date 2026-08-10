> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE ScopedTypeVariables #-}
> {-# LANGUAGE TemplateHaskell #-}
> {-# LANGUAGE UnicodeSyntax #-}

RenderMidi
William Clements
July 7, 2026

> module PLib.Music.RenderMidi where
>
> import qualified Codec.Midi              as M
> import Control.Lens
> import qualified Control.Monad           as CM
> import Data.IntMap.Strict ( IntMap )
> import qualified Data.IntMap.Strict      as IntMap
> import Data.IntSet ( IntSet )
> import qualified Data.IntSet             as IntSet
> import qualified Data.Map.Strict         as Map
> import Data.Maybe
> import Data.List
> import qualified Data.Vector.Strict      as VB
> import qualified Data.Vector.Unboxed     as VU
> import Euterpea.IO.Audio.Types
> import Euterpea.IO.MIDI ( fromMidi )
> import Euterpea.IO.MIDI.ToMidi2
> import Euterpea.Music
> import PLib.Debug
> import PLib.Music.Siren
> import PLib.Repro.Render2
> import PLib.SoundFont.Utility hiding ( NoteOn )

In order of appearance SimpleMsg, NoteMsg, and Evt RSF ================================================================
 
> data SimpleMsg = SE (Rational, AbsPitch, Volume, Int, NEvent) | T (Rational, Rational)
>   deriving (Eq, Show)
> instance Ord SimpleMsg where
>   compare (SE (t, _, _, _, _)) (SE (t', _, _, _, _))       = compare t t'
>   compare (T (t, _))           (SE (t', _, _, _, _))       = compare t t'
>   compare (SE (t, _, _, _, _)) (T (t', _))                 = compare t t'
>   compare (T (t, _))           (T (t', _))                 = compare t t'
> data NEvent = On | Off
>   deriving (Eq, Show)

-----------------------------------------------------------------------------------------------------------------------

> data NoteMsg                             =
>   NoteMsg {
>     smTime             :: Rational
>   , smPitch            :: AbsPitch
>   , smVelocity         :: Volume
>   , smInstId           :: Int
>   , smOnOff            :: NEvent}
>   deriving (Eq, Show)

-----------------------------------------------------------------------------------------------------------------------

> type Evt a                               = (Double, NoteEvt a) -- Timestamp in seconds, and the note event
> data NoteEvt a                           = NoteOn NoteId Dur a | NoteOff NoteId
> type RSF                                 = AudSF () (Double, Double)

Play Midi file directly to WAV ========================================================================================
 
> simpleAssign           :: SimpleMsg → Maybe NoteMsg
> simpleAssign (SE (t, p, v, i, n))        = Just $ NoteMsg t p v i n
> simpleAssign (T (_, _))                  = Nothing
>
> pairNoteMsgs           :: [(InstrumentName, Instr (Stereo AudRate))] → [NoteMsg] → [Evt RSF]
> pairNoteMsgs imap nms                    = if null nms || IntSet.null ons || IntSet.null offs
>                                               then []
>                                               else matchOffs
>   where
>     vNM                                  = VB.fromList nms
>     (ons, offs)                          = IntSet.partition isOn (IntSet.fromRange (0, VB.length vNM - 1))
>                                              where isOn ix = On == (vNM VB.! ix).smOnOff
>
>     matchOffs          :: [Evt RSF]
>     matchOffs                            = fst $ foldl' accumer ([], offs) (zip [0..] (IntSet.toList ons))
>       where
>         accumer        :: ([Evt RSF], IntSet) → (NoteId, Int) → ([Evt RSF], IntSet)
>         accumer (acc, avail) (nId, on)   =
>           let
>             (adds, avail')               = matcher avail nId on
>           in
>             (acc ++ adds, avail')
>         matcher avail nId on             =
>           let
>             consume off                  = (smarten nId (vNM VB.! on) (vNM VB.! off), IntSet.delete off avail)
>             cands                        = IntSet.filter matches avail
>                                              where matches off = confirm (vNM VB.! on) (vNM VB.! off)
>             cand                         = if IntSet.null cands then Nothing else Just $ IntSet.findMin cands
>           in
>             maybe ([], avail) consume cand
>         confirm (NoteMsg _ p1 _ i1 onoff1) (NoteMsg _ p2 _ i2 onoff2)
>                                          = i1 == i2 && p1 == p2 && onoff1 == On && onoff2 == Off
>         smarten            :: NoteId → NoteMsg → NoteMsg → [Evt RSF]
>         smarten nId (NoteMsg time1 pitch velo instId _) (NoteMsg time2 _ _ _ _)
>                                          =
>           let
>             rsf            :: RSF        = lookupInstr (toEnum instId) imap (time2 - time1) pitch velo []
>           in
>             [(fromRational time1, NoteOn nId (time2 - time1) rsf), (fromRational time2, NoteOff nId)]
>
> midiToEvents :: M.Midi → [[SimpleMsg]]
> midiToEvents m = distributeTempos $ map (map (applyTD $ M.timeDiv m)) ts
>     where
>         ts = map (simplifyTrack 0 . addTrackTicks 0) (M.tracks m)
>
>         distributeTempos :: [[SimpleMsg]] → [[SimpleMsg]]
>         distributeTempos tracks = if length tracks > 1
>                                     then map (sort . (head tracks ++)) (tail tracks)
>                                     else tracks -- must be a single-track file with embedded tempo changes.
>         addTrackTicks :: Int → [(M.Ticks, a)] → [(M.Ticks, a)]
>         addTrackTicks _ [] = []
>         addTrackTicks sum ((t,x):ts) = (t+sum,x) : addTrackTicks (t+sum) ts
>         simplifyTrack :: Int → [(M.Ticks, M.Message)] → [SimpleMsg]
>         simplifyTrack _ [] = []
>         simplifyTrack icur ((t,m):ts) = 
>           case m of
>               (M.NoteOn _ p v) → SE (fromIntegral t, p, v, icur, if v > 0 then On else Off) : simplifyTrack icur ts
>               (M.NoteOff _ p v) → SE (fromIntegral t, p, v, icur, Off) : simplifyTrack icur ts
>               (M.ProgramChange c p) → simplifyTrack (if c==9 then (-1) else p) ts 
>               (M.TempoChange x) → T (fromIntegral t, fromIntegral x) : simplifyTrack icur ts
>               _ → simplifyTrack icur ts
>         applyTD :: M.TimeDiv → SimpleMsg → SimpleMsg
>         applyTD tdw x =  case x of
>                            T(t,i) → T(fixT tdw t, i) 
>                            SE(t,p,v,i,e) → SE(fixT tdw t, p, v, i, e)
>         fixT tdw t = 
>           case tdw of
>              M.TicksPerBeat td → t / (fromIntegral td * 4)
>              M.TicksPerSecond fps tpf → t / fromIntegral (fps * tpf)
>
> extractNoteEvts        :: M.Midi → [(InstrumentName, Instr (Stereo AudRate))] → IO [Evt RSF]
> extractNoteEvts midi imap                = do
>   let ses              :: [[SimpleMsg]]  = midiToEvents midi
>   putStrLn $ unwords ["\n", "ses", show ses]
>   let nms              :: [[NoteMsg]]    = map (mapMaybe simpleAssign) ses
>   putStrLn $ unwords ["\n", "nms", show nms]
>   let evts             :: [Evt RSF]      = sortOn fst $ concatMap (pairNoteMsgs imap) nms
>   let select           :: (Double, NoteEvt RSF) → String
>       select (_, NoteOn nid dur _)   = unwords ["On", show nid, show dur]
>       select (_, NoteOff nid)        = unwords ["Off", show nid]
>   putStrLn $ unwords ["\n", "evts", show (map select evts)]
>
>   return evts
>
> data RenderBlock                         =
>   RenderBlock {
>     _rbNumChannels     :: Int -- should always be one or two
>   , _rbNumPoints       :: Int -- the size of the sample = duration of the note in ticks
>   , _rbMyTick          :: Int -- the tick at which this note was started
>   , _rbSamples         :: Either (VU.Vector Double) (VU.Vector (Double, Double))}
>   deriving Show
> data RenderSeed                          =
>   RenderSeed {
>     _rsCurrentTick     :: Int
>   , _rsEvts            :: [Evt RSF]
>   , _rsMap             :: IntMap RenderBlock}
> makeLenses ''RenderBlock
> makeLenses ''RenderSeed
>
> renderMidi             :: String
>                           → M.Midi
>                           → [(InstrumentName, Instr (Stereo AudRate))]
>                           → IO (Double, VU.Vector (Double, Double))
> renderMidi name midi imap                = do
>   putStrLn $ unwords [name, "# trax", show $ length midi.tracks]
>   print midi.fileType
>   print midi.timeDiv
>
>   evts                                   ← extractNoteEvts midi imap
>   CM.when (null evts)                    (error "empty song dataset")
>
>   let
>     sr                 :: Double         = 44_100
>     durAll             :: Double         = fst (last evts)
>     numTicksAll        :: Int            = truncate $ sr * durAll
>
>     nextTick           :: RenderSeed → ((Double, Double), RenderSeed)
>     nextTick (RenderSeed curT evts m)
>       | traceNow trace_NT False          = undefined
>       | otherwise                        = (IntMap.foldl' (addPoint curT) zero m', seed')
>       where
>        fName                             = "nextTick"
>        trace_NT                          = unwords [fName, show curT, if null go then "" else unwords ["go!!!", show $ map fst go]]
>
>        fencePost       :: Double         = fromIntegral curT / sr
>        (go, evts')                       = span ((<= fencePost) . fst) evts
>        m'                                = modMap curT m go
>        seed'                             = RenderSeed (curT + 1) evts' m'
> 
>     addPoint           :: Int → (Double, Double) → RenderBlock → (Double, Double)
>     addPoint tick sIn (RenderBlock _ _ myTick esamples)
>                                          = either doMono doStereo esamples
>       where
>         offsetT        :: Int            = tick - myTick
>         doMono iv                        = mix sIn (iv VU.! offsetT, iv VU.! offsetT)
>         doStereo iv                      = if offsetT >= VU.length iv then sIn else mix sIn (iv VU.! offsetT)
>
>     modMap             :: Int → IntMap RenderBlock → [Evt RSF] → IntMap RenderBlock
>     modMap myTick                        = foldl' mod
>       where
>         mod m (_, NoteOn nid dur sf)     =
>           let
>             rb                           = RenderBlock 2 numPoints myTick evec
>           in
>             IntMap.insert nid rb m
>           where
>             numPoints                    = truncate $ sr * fromRational dur
>             evec                         = Right $ toSamples (fromRational dur) sf
>         mod m (_, NoteOff nid)           = IntMap.delete nid m
>
>   putStrLn $ unwords ["numTicks", show numTicksAll]
>
>   let
>     seed                                 = RenderSeed 0 evts IntMap.empty
>     completed          :: VU.Vector (Double, Double)
>                                          = VU.unfoldrExactN numTicksAll nextTick seed
>   return (durAll, completed)

Conversion functions between midi file path and Song ==================================================================
 
> convertFromMidi        :: Bool → FilePath → IO Song
> convertFromMidi monster path             = do
>   midi_                                  ← M.importFile path
>   let midi                               = case midi_ of
>                                              Left err → error err
>                                              Right m  → m
>   let music                              = if monster
>                                              then rest 0
>                                              else fromMidi midi
>   let midiEither                         = if monster
>                                              then Right midi
>                                              else Left ""
>   return $ Song (removeExtension path) music Map.empty midiEither
> 
> convertToMidi        :: FilePath → Song → IO ()
> convertToMidi path song                  = do
>   writeMidi2 path song.songMusic

The End