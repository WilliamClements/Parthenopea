> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE ScopedTypeVariables #-}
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
> import qualified Data.Vector.Strict      as VB
> import qualified Data.Vector.Unboxed     as VU
> import Euterpea.IO.Audio.Types
> import Euterpea.Music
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

Play Midi file directly to WAV ========================================================================================
 
> simpleAssign           :: SimpleMsg → Maybe NoteMsg
> simpleAssign (SE (t, p, v, i, n))        = Just $ NoteMsg (t*2) p v i n
> simpleAssign (T (_, _))                  = Nothing
>
> pairNoteMsgs           :: [(InstrumentName, Instr (Stereo AudRate))] → [NoteMsg] → [Evt RSF]
> pairNoteMsgs imap _nms                   = if null _nms || IntSet.null ons || IntSet.null offs
>                                               then []
>                                               else matchOffs
>   where
>     vNM                :: VB.Vector NoteMsg
>                                          = VB.fromList _nms
>     nMsgs              :: Int            = VB.length vNM
>     ons, offs          :: IntSet
>     (ons, offs)                          = IntSet.partition isOn (IntSet.fromRange (0, nMsgs - 1))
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
>         matcher        :: IntSet → NoteId → Int → ([Evt RSF], IntSet)
>         matcher avail nId on             =
>           let
>             consume off                  = (thumbs nId (vNM VB.! on) (vNM VB.! off), IntSet.delete off avail)
>             cands                        = IntSet.filter matches avail
>                                              where matches off = confirm (vNM VB.! on) (vNM VB.! off)
>             cand                         = if IntSet.null cands then Nothing else Just $ IntSet.findMin cands
>           in
>             maybe ([], avail) consume cand
>         confirm        :: NoteMsg → NoteMsg → Bool
>         confirm (NoteMsg t1 p1 _ i1 onoff1) (NoteMsg t2 p2 _ i2 onoff2)
>                                          =     t1 <= t2
>                                             && i1 == i2 && p1 == p2
>                                             && onoff1 == On && onoff2 == Off
>         thumbs         :: NoteId → NoteMsg → NoteMsg → [Evt RSF]
>         thumbs nId (NoteMsg time1 pitch velo instId _) (NoteMsg time2 _ _ _ _)
>                                          =
>           let
>             inst       :: InstrumentName = if instId < 0
>                                              then Percussion
>                                              else toEnum instId
>             rsf        :: RSF            = lookupInstr inst imap (time2 - time1) pitch velo []
>             tooShort   :: Bool           = (fromRational (time2 - time1) < (7 * minDeltaT))
>           in
>             if tooShort
>               then []
>               else [(fromRational time1, NoteOn nId (time2 - time1) rsf), (fromRational time2, NoteOff nId)]
>
> midiToEvents           :: M.Midi → [[SimpleMsg]]
> midiToEvents m                           = distributeTempos $ map (map (applyTD $ M.timeDiv m)) ts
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
>     applyTD            :: M.TimeDiv → SimpleMsg → SimpleMsg
>     applyTD tdw x                        =
>       case x of
>         T(t,i)                           → T(fixT tdw t, i) 
>         SE(t,p,v,i,e)                    → SE(fixT tdw t, p, v, i, e)
>     fixT               :: M.TimeDiv → Rational → Rational
>     fixT tdw t                           = 
>       case tdw of
>          M.TicksPerBeat td               → t / (fromIntegral td * 4)
>          M.TicksPerSecond fps tpf        → t / fromIntegral (fps * tpf)
>
> extractNoteMsgs        :: M.Midi → IO [[NoteMsg]]
> extractNoteMsgs midi                     = do
>   let ses              :: [[SimpleMsg]]  = midiToEvents midi
>   -- putStrLn $ unwords ["\n", "ses", show ses]
>   let nms              :: [[NoteMsg]]    = map (mapMaybe simpleAssign) ses
>   -- putStrLn $ unwords ["\n", "nms", show nms]
>
>   return nms
>
> extractNoteEvts        :: [[NoteMsg]] → [(InstrumentName, Instr (Stereo AudRate))] → IO [Evt RSF]
> extractNoteEvts nms imap                 = return $ sortOn fst $ concatMap (pairNoteMsgs imap) nms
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
> renderMidi             :: [[NoteMsg]]
>                           → [(InstrumentName, Instr (Stereo AudRate))]
>                           → IO (Double, VU.Vector (Double, Double))
> renderMidi nms imap                      = do
>   nevts                                  ← extractNoteEvts nms imap
>   CM.when (null nevts)                   (error "empty song dataset")
>
>   let
>     sr                 :: Double         = 44_100
>     durAll             :: Double         = fst (last nevts)
>     numTicksAll        :: Int            = truncate $ sr * durAll
>
>     nextTick           :: RenderSeed → ((Double, Double), RenderSeed)
>     nextTick (RenderSeed curT evts m)    = (IntMap.foldl' (addPoint curT) zero m', seed')
>       where
>        fencePost       :: Double         = fromIntegral curT / sr
>        (go, evts')                       = span ((<= fencePost) . fst) evts
>        m'                                = modMap curT m go
>        seed'                             = RenderSeed (curT + 1) evts' m'
> 
>     addPoint           :: Int → (Double, Double) → RenderBlock → (Double, Double)
>     addPoint tick sIn (RenderBlock _ numPoints myTick esamples)
>                                          = either doMono doStereo esamples
>       where
>         dt             :: Int            = tick - myTick
>         doStereo iv                      = if dt >= numPoints then sIn else mix sIn (iv VU.! dt)
>
>         doMono iv                        = mix sIn (iv VU.! dt, iv VU.! dt)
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
>             evec                         = Right $ toVector (fromRational dur) sf
>         mod m (_, NoteOff nid)           = IntMap.delete nid m
>
>   putStrLn $ unwords ["numTicks", show numTicksAll]
>
>   let
>     seed                                 = RenderSeed 0 nevts IntMap.empty
>     completed                            = VU.unfoldrExactN numTicksAll nextTick seed
>
>   return (durAll, completed)
>
> outputVecToWav         :: Bool → String → VU.Vector (Double, Double) → IO ()
> outputVecToWav donorm name vecDD         = do
>   let maxabs           :: Double         = VU.foldl' inabs 0 vecDD
>                                              where inabs fore aft = max fore (uncurry max aft)
>   let fact                               = if not donorm
>                                              then 0.999
>                                              else 0.999 / maxabs
>   let vecI             :: VU.Vector Int32
>                                          = collapseVector fact vecDD
>   let aud = Audio { sampleRate           = 44_100,
>                     channelNumber        = 2,
>                     sampleData           = vectorToUArray vecI }
>   W.exportFile (name ++ ".wav") aud
>   where
>     vectorToUArray     :: ∀ e . (VU.Unbox e, UA.IArray UA.UArray e) ⇒ VU.Vector e → UA.UArray Int e
>     vectorToUArray vec                   =
>       let
>         len = VU.length vec
>       in
>         UA.array (0, len - 1) [ (i, vec VU.! i) | i ← [0 .. len - 1] ]
>
>     collapseVector :: Double → VU.Vector (Double, Double) → VU.Vector Int32
>     collapseVector fact vec          =
>       let
>         nextTick n                   = (v, n + 1)
>           where
>             (aL, aR)                 = vec VU.! (n `div` 2)
>             v          :: Int32      = if even n
>                                          then (fromSample . (*fact)) aL
>                                          else (fromSample . (*fact)) aR
>       in
>         VU.unfoldrExactN (2 * VU.length vec) nextTick 0

The End