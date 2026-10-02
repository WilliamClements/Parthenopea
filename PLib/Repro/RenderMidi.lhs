> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE TemplateHaskell #-}
> {-# LANGUAGE UnicodeSyntax #-}

RenderMidi
William Clements
July 7, 2026

> module PLib.Repro.RenderMidi where
>
> import qualified Codec.Midi              as M
> import qualified Codec.Wav               as W
> import Control.Lens
> import qualified Control.Monad           as CM
> import Data.Array.Unboxed                as UA
> import Data.Audio                        as A
> import Data.Int
> import Data.IntMap.Strict ( IntMap )
> import qualified Data.IntMap.Strict      as IntMap
> import Data.IntSet ( IntSet )
> import qualified Data.IntSet             as IntSet
> import Data.Maybe
> import Data.List
> import Data.Text (Text)
> import qualified Data.Text               as T
> import qualified Data.Text.IO            as TIO
> import qualified Data.Vector.Strict      as VB
> import qualified Data.Vector.Unboxed     as VU
> import Euterpea.IO.Audio.Types
> import Euterpea.Music
> import PLib.Music.SirenWork
> import PLib.Repro.Render2
> import PLib.SoundFont.Directives
> import PLib.SoundFont.Utility

Play Midi file directly to WAV ========================================================================================

> type Evt a                               = (Double, NoteEvt a) -- Timestamp in seconds, and the note event
> data NoteEvt a                           =   NoteStarted NoteId (Double, a)
>                                            | NoteReleased NoteId
>                                            | NoteDead NoteId
>
> extractNoteMsgs        :: M.Midi → IO [[NoteMsg]]
> extractNoteMsgs midi                     = do
>   let sms              :: [[SimpleMsg]]  = midiToSimpleMsgs midi
>   let nms              :: [[NoteMsg]]    = map (mapMaybe simpleAssign) sms
>   return nms
>   where
>     simpleAssign (SE (t, p, v, i, n))    = Just $ NoteMsg (t*2) p v i n
>     simpleAssign (T (_, _))              = Nothing
>
> extractNoteEvts        :: [(InstrumentName, Instr (Stereo AudRate))] → [[NoteMsg]] → IO [Evt RSF]
> extractNoteEvts imap nms                 = return $ sortOn fst $ concatMap (advanceNoteMsgs imap) nms
>
> advanceNoteMsgs        :: [(InstrumentName, Instr (Stereo AudRate))] → [NoteMsg] → [Evt RSF]
> advanceNoteMsgs imap nms                 =
>   if null nms || IntSet.null ons || IntSet.null offs
>     then []
>     else fst $ foldl' (uncurry accumer) ([], offs) (zip [0..] (IntSet.toList ons))
>   where
>     vNM                :: VB.Vector NoteMsg
>                                          = VB.fromList nms
>     nMsgs              :: Int            = VB.length vNM
>     ons, offs          :: IntSet
>     (ons, offs)                          = IntSet.partition isOn (IntSet.fromRange (0, nMsgs - 1))
>                                              where isOn ix = On == (vNM VB.! ix) ^. smOnOff
>
>     accumer            :: [Evt RSF] → IntSet → (NoteId, Int) → ([Evt RSF], IntSet)
>     accumer soFar avail (nId, on)         =
>       let
>         (adds, avail')                   = matcher avail nId on
>       in
>         (soFar ++ adds, avail')
>
>     matcher            :: IntSet → NoteId → Int → ([Evt RSF], IntSet)
>     matcher avail nId on                 =
>       let
>         consume off                      = (spewNoteEvts nId (vNM VB.! on) (vNM VB.! off), IntSet.delete off avail)
>         cands                            = IntSet.filter matches avail
>                                              where matches off = confirm (vNM VB.! on) (vNM VB.! off)
>         cand                             = if IntSet.null cands then Nothing else Just $ IntSet.findMin cands
>       in
>         maybe ([], avail) consume cand
>
>     confirm (NoteMsg t1 p1 _ i1 onoff1) (NoteMsg t2 p2 _ i2 onoff2)
>                                          =
>          t1 <= t2 && i1 == i2 && p1 == p2 && onoff1 == On && onoff2 == Off
>
>     spewNoteEvts nId (NoteMsg time1_ pitch velo instId _) (NoteMsg time2_ _ _ _ _)
>                                          =
>       let
>         fName                            = "spewNoteEvts"
>
>         (time1, time2)                   = (time1_, time2_) & both %~ fromRational
>         inst           :: InstrumentName = if instId < 0
>                                              then Percussion
>                                              else toEnum instId
>         (lifetime, rsf)                  = lookupInstr inst imap (time2_ - time1_) pitch velo []
>         time3                            = time1 + lifetime
>
>         started, released, dead
>                        :: Evt RSF
>         started                          = (time1, NoteStarted  nId   (lifetime, rsf))
>         released                         = (time2, NoteReleased nId)
>         dead                             = (time3, NoteDead     nId)
>       in
>         profess
>           (lifetime > (7 * minDeltaT))
>           (T.unwords [fName, "lifetime", T.show (time1, time2, time3), "is too short"])
>           [started, released, dead]
>
> midiToSimpleMsgs       :: M.Midi → [[SimpleMsg]]
> midiToSimpleMsgs m                       = distributeTempos $ map (map (applyTimeDiv $ M.timeDiv m)) ts
>   where
>     ts                                   = map (simplifyTrack 0 . addTrackTicks 0) (M.tracks m)
>
>     distributeTempos   :: [[SimpleMsg]] → [[SimpleMsg]]
>     distributeTempos tracks              = if length tracks > 1
>                                              then map (sort . (head tracks ++)) (tail tracks)
>                                              else tracks -- must be a single-track file with embedded tempo changes.
>     addTrackTicks      :: Int → [(M.Ticks, a)] → [(M.Ticks, a)]
>     addTrackTicks _ []                   = []
>     addTrackTicks sum ((t,x):ts)         = (t+sum,x) : addTrackTicks (t+sum) ts
>     simplifyTrack      :: Int → [(M.Ticks, M.Message)] → [SimpleMsg]
>     simplifyTrack _ []                   = []
>     simplifyTrack icur ((t,m):ts)        = 
>       case m of
>           (M.NoteOn _ p v)               → SE (fromIntegral t, p, v, icur, if v > 0 then On else Off) : simplifyTrack icur ts
>           (M.NoteOff _ p v)              → SE (fromIntegral t, p, v, icur, Off) : simplifyTrack icur ts
>           (M.ProgramChange c p)          → simplifyTrack (if c==9 then ( -1 ) else p) ts 
>           (M.TempoChange x)              → T (fromIntegral t, fromIntegral x) : simplifyTrack icur ts
>           _                              → simplifyTrack icur ts
>     applyTimeDiv       :: M.TimeDiv → SimpleMsg → SimpleMsg
>     applyTimeDiv tdw x                    =
>       case x of
>         T(t,i)                           → T(fixT tdw t, i) 
>         SE(t,p,v,i,e)                    → SE(fixT tdw t, p, v, i, e)
>     fixT               :: M.TimeDiv → Rational → Rational
>     fixT tdw t                           = 
>       case tdw of
>          M.TicksPerBeat td               → t / (fromIntegral td * 4)
>          M.TicksPerSecond fps tpf        → t / fromIntegral (fps * tpf)
>
> data RenderBlock                         =
>   RenderBlock {
>     _rbNumChannels     :: Int -- should always be two; maybe support one later for efficiency
>   , _rbNumPoints       :: Int -- the size of the sample = duration of the note in ticks
>   , _rbMyTick          :: Int -- the tick at which this note was started
>   , _rbSample          :: Either (VU.Vector Double) (VU.Vector (Double, Double))}
>   deriving Show
> data RenderSeed                          =
>   RenderSeed {
>     _rsCurrentTick     :: Int
>   , _rsEvts            :: [Evt RSF]
>   , _rsMap             :: IntMap RenderBlock}
> makeLenses ''RenderBlock
> makeLenses ''RenderSeed
>
> renderMidi             :: [(InstrumentName, Instr (Stereo AudRate))]
>                           → [[NoteMsg]]
>                           → IO (Double, VU.Vector (Double, Double))
> renderMidi imap nms                      = do
>   nevts                                  ← extractNoteEvts imap nms
>   CM.when (null nevts)                   (invokeError "empty song dataset")
>
>   let
>     sr                 :: Double         = fromIntegral stdSampleRate44_100
>     durAll                               = fst (last nevts)
>     numTicksAll        :: Int            = truncate $ sr * durAll
>
>     nextTick           :: RenderSeed → ((Double, Double), RenderSeed)
>     nextTick (RenderSeed curT evts m)    = (IntMap.foldl' (addPoint curT) zero m', seed')
>       where
>        fencePost       :: Double         = fromIntegral curT / sr
>        go, evts'       :: [Evt RSF]
>        (go, evts')                       = span ((<= fencePost) . fst) evts
>        m'              :: IntMap RenderBlock
>                                          = remapForTick curT m go
>        seed'                             = RenderSeed (curT + 1) evts' m'
> 
>     addPoint           :: Int → (Double, Double) → RenderBlock → (Double, Double)
>     addPoint tick sIn (RenderBlock _ numPoints myTick esamples)
>                                          = either doMono doStereo esamples
>       where
>         dt             :: Int            = tick - myTick
>         doStereo iv                      = if dt >= numPoints then sIn else mix sIn (iv VU.! dt)
>         doMono iv                        = mix sIn (iv VU.! dt, iv VU.! dt)
>
>     remapForTick       :: Int → IntMap RenderBlock → [Evt RSF] → IntMap RenderBlock
>     remapForTick myTick                  = foldl' mod
>       where
>         mod m (_, NoteStarted nid (lifetime, sf))
>                                          =
>           let
>             rb                           =
>               RenderBlock
>                 2 
>                 (truncate $ sr * lifetime) 
>                 myTick 
>                 (Right $ toVector lifetime sf)
>           in
>             IntMap.insert nid rb m
>         mod m (_, NoteDead nid)           = IntMap.delete nid m
>         mod m (_, NoteReleased _)         = m
>
>   TIO.putStrLn $ T.unwords ["numTicks", T.show numTicksAll]
>
>   let
>     seed                                 = RenderSeed 0 nevts IntMap.empty
>     theAudio                             = VU.unfoldrExactN numTicksAll nextTick seed
>
>   return (durAll, theAudio)
>
> outputVecToWav         :: Directives → Text → VU.Vector (Double, Double) → IO ()
> outputVecToWav dives name vecDD          = do
>   let donorm                             = dives.synthSwitches.normalizingOutput
>   let
>     maxabs             :: Double         = VU.foldl' inabs 0 vecDD
>       where inabs accum sample           = max accum (uncurry max (sample & both %~ abs))
>   let fact                               = if not donorm
>                                              then 0.999
>                                              else 0.999 / maxabs
>   let vecI             :: VU.Vector Int32
>                                          = collapseVector fact vecDD
>   let aud = Audio { sampleRate           = fromIntegral stdSampleRate44_100,
>                     channelNumber        = 2,
>                     sampleData           = vectorToUArray vecI }
>   W.exportFile (T.unpack (name `T.append` ".wav")) aud
>   where
>     vectorToUArray     :: ∀ e . (VU.Unbox e, UA.IArray UA.UArray e) ⇒ VU.Vector e → UA.UArray Int e
>     vectorToUArray vec                   =
>       let
>         len                              = VU.length vec
>       in
>         UA.array (0, len - 1) [ (i, vec VU.! i) | i ← [0 .. len - 1] ]
>
>     collapseVector     :: Double → VU.Vector (Double, Double) → VU.Vector Int32
>     collapseVector fact vec              =
>       let
>         nextTick n                       = (v, n + 1)
>           where
>             (aL, aR)                     = vec VU.! (n `div` 2)
>             v          :: Int32          = if even n
>                                              then (fromSample . (*fact)) aL
>                                              else (fromSample . (*fact)) aR
>       in
>         VU.unfoldrExactN (2 * VU.length vec) nextTick 0

The End