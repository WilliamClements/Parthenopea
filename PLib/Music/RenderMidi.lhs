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
> -- import Data.IntMap ( IntMap )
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
> import PLib.Music.Siren
> import PLib.SoundFont.Utility

Play Midi file directly to WAV ========================================================================================
 
> data NEvent = On | Off
>   deriving (Eq, Show, Ord)

> data SimpleMsg = SE (Rational, AbsPitch, Volume, Int, NEvent) | T (Rational, Rational)
>   deriving (Eq, Show)
> instance Ord SimpleMsg where
>   compare (SE (t, _, _, _, _)) (SE (t', _, _, _, _))       = compare t t'
>   compare (T (t, _)) (SE (t', _, _, _, _))                 = compare t t'
>   compare (SE (t, _, _, _, _)) (T (t', _))                 = compare t t'
>   compare (T (t, _)) (T (t', _))                           = compare t t'
>
> data NoteMsg                             =
>   NoteMsg {
>     smTime             :: Rational
>   , smPitch            :: AbsPitch
>   , smVelocity         :: Volume
>   , smInstId           :: Int
>   , smOnOff            :: NEvent
>   , smPairId           :: Maybe Int}
>   deriving (Eq, Ord, Show)
> gmKind                 :: NoteMsg  → GMKind
> gmKind nm                                = if nm.smInstId /= -1
>                                              then Left (toEnum nm.smInstId)
>                                              else Right (toEnum nm.smPitch)
>
> simpleAssign           :: SimpleMsg → Maybe NoteMsg
> simpleAssign (SE (t, p, v, i, n))        = Just $ NoteMsg t p v i n Nothing
> simpleAssign (T (_, _))                  = Nothing
>
> pairNoteMsgs           :: [NoteMsg] → [NoteMsg]
> pairNoteMsgs nms                         = if null nms || IntSet.null ons || IntSet.null offs
>                                               then []
>                                               else matchOffs vNotes ons offs
>   where
>     vNotes                               = VB.fromList nms
>     (ons, offs)                          = IntSet.partition isOn (IntSet.fromRange (0, VB.length vNotes - 1))
>                                              where isOn ix = On == (vNotes VB.! ix).smOnOff
>
> matchOffs              :: VB.Vector NoteMsg → IntSet → IntSet → [NoteMsg]
> matchOffs vNotes ons offs                = fst $ IntSet.foldl' accumer ([], offs) ons
>   where
>     accumer (acc, avail) on              = (acc ++ adds, avail')
>       where
>         (adds, avail')                   = matcher avail on
>
>     matcher offsFold on                  = maybe ([], offsFold) consume cand
>       where
>         consume off                      = ([vNotes VB.! on, vNotes VB.! off], IntSet.delete off offsFold)
>
>         cands                            = IntSet.filter matches offsFold
>                                              where matches off = confirm (vNotes VB.! on) (vNotes VB.! off)
>         cand                             = if IntSet.null cands then Nothing else Just $ IntSet.findMin cands
>
>     confirm msg1 msg2                    =    msg1.smInstId == msg2.smInstId
>                                            && msg1.smPitch == msg2.smPitch
>                                            && msg1.smOnOff == On
>                                            && msg2.smOnOff == Off
>
> midiToEvents :: M.Midi -> [[SimpleMsg]]
> midiToEvents m = distributeTempos $ map (map (applyTD $ M.timeDiv m)) ts
>     where
>         ts = map (simplifyTrack 0 . addTrackTicks 0) (M.tracks m)
>
>         distributeTempos :: [[SimpleMsg]] -> [[SimpleMsg]]
>         distributeTempos tracks = if length tracks > 1
>                                     then map (sort . (head tracks ++)) (tail tracks)
>                                     else tracks -- must be a single-track file with embedded tempo changes.
>         addTrackTicks :: Int -> [(M.Ticks, a)] -> [(M.Ticks, a)]
>         addTrackTicks _ [] = []
>         addTrackTicks sum ((t,x):ts) = (t+sum,x) : addTrackTicks (t+sum) ts
>         simplifyTrack :: Int -> [(M.Ticks, M.Message)] -> [SimpleMsg]
>         simplifyTrack _ [] = []
>         simplifyTrack icur ((t,m):ts) = 
>           case m of
>               (M.NoteOn _ p v) -> SE (fromIntegral t, p, v, icur, if v > 0 then On else Off) : simplifyTrack icur ts
>               (M.NoteOff _ p v) -> SE (fromIntegral t, p, v, icur, Off) : simplifyTrack icur ts
>               (M.ProgramChange c p) -> simplifyTrack (if c==9 then (-1) else p) ts 
>               (M.TempoChange x) -> T (fromIntegral t, fromIntegral x) : simplifyTrack icur ts
>               _ -> simplifyTrack icur ts
>         applyTD :: M.TimeDiv -> SimpleMsg -> SimpleMsg
>         applyTD tdw x =  case x of
>                            T(t,i) -> T(fixT tdw t, i) 
>                            SE(t,p,v,i,e) -> SE(fixT tdw t, p, v, i, e)
>         fixT tdw t = 
>           case tdw of
>              M.TicksPerBeat td -> t / (fromIntegral td * 4)
>              M.TicksPerSecond fps tpf -> t / fromIntegral (fps * tpf)
>
> extractNoteMsgs        :: M.Midi → IO [NoteMsg]
> extractNoteMsgs midi                     = do
>   let seList = midiToEvents midi
>     -- KEEP putStrLn $ unwords ["\n", fName, "seList", show seList]
>         
>   let flatList = concatMap (pairNoteMsgs . mapMaybe simpleAssign) seList
>     -- KEEP putStrLn $ unwords ["\n", fName, "flatList", show flatList]
>
>   let sorted = sortOn smTime $ zipWith assign flatList [0..]
>                                  where assign sm i = sm {smPairId = Just $ i `div` 2}
>     -- KEEP  putStrLn $ unwords ["\n", fName, "sorted", show sorted]
>   return sorted
>
>
> data RenderBlock                         =
>   RenderBlock {
>     _rbNumChannels      :: Int -- should always be one or two
>   , _rbNumSamples       :: Int -- the size of the sample = duration of the note in ticks
>   , _rbMyTick           :: Int -- the tick at which this note was started
>   , _rbSamples          :: Either (VU.Vector Double) (VU.Vector (Double, Double))}
>   deriving Show
> makeLenses ''RenderBlock
>
> data RenderSeed                          =
>   RenderSeed {
>     rsCurrentTick      :: Int
>   , rsNoteMsgs         :: [NoteMsg]
>   , rsMap              :: IntMap RenderBlock}
>   deriving Show
> makeLenses ''RenderSeed
>
> renderMidi             :: String -> M.Midi -> IO Double
> renderMidi name midi                     = do
>   putStrLn $ unwords [name, "# trax", show $ length midi.tracks]
>   print midi.fileType
>   print midi.timeDiv
>
>   nms                                    <- extractNoteMsgs midi
>   CM.when (null nms)                     (error "empty song dataset")
>
>   let
>     sr                 :: Rational       = 44_100
>     endTime            :: Rational       = (last nms).smTime
>     numTicks           :: Int            = convertToTicks sr endTime
>
>     nextTick           :: RenderSeed → ((Double, Double), RenderSeed)
>     nextTick (RenderSeed curT ns m)      = (samplePoint, RenderSeed (curT + 1) ns'  m')
>       where
>        (go, ns')                         = span ((<= curT) . convertToTicks sr . smTime) ns
>        m'                                = modMap m go
>        samplePoint     :: (Double, Double)
>        samplePoint                       = IntMap.foldl' (addPoint curT) zero m'
> 
>     addPoint           :: Int → (Double, Double) → RenderBlock → (Double, Double)
>     addPoint tick sIn (RenderBlock _ _ myTick esamples)
>                                          = either doMono doStereo esamples
>       where
>         offsetT        :: Int            = tick - myTick
>
>         doMono         :: VU.Vector Double → (Double, Double)
>         doMono iv                        = mix sIn (iv VU.! offsetT, iv VU.! offsetT)
>
>         doStereo       :: VU.Vector (Double, Double) → (Double, Double)
>         doStereo iv                      = mix sIn $ iv VU.! offsetT
>
>     modMap             :: IntMap RenderBlock → [NoteMsg] → IntMap RenderBlock
>     modMap m nms                         = foldl' mod m nms
>       where
>         mod m (NoteMsg _ _ _ _ On (Just pairId))
>                                          = IntMap.insert pairId rb m
>         mod m (NoteMsg _ _ _ _ Off (Just pairId))
>                                          = IntMap.delete pairId m
>         mod _ _                          = error "RenderMidi.modMap: unexpected NoteMsg"
>         rb             :: RenderBlock    = RenderBlock 2 0 0 (Right $ VU.replicate 0 (0, 0)) -- WOX
>
>   putStrLn $ unwords ["endTime", show endTime, "numTicks", show numTicks]
>   let
>     seed               :: RenderSeed       = RenderSeed 0 nms IntMap.empty
>     completed          :: VU.Vector (Double, Double)
>                                          = VU.unfoldrExactN numTicks nextTick seed
>   putStrLn $ unwords ["length completed", show $ VU.length completed]
>   return 0 -- TODO: implement actual playback of the sorted NoteMsg list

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