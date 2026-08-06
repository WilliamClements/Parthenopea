> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE ScopedTypeVariables #-}
> {-# LANGUAGE UnicodeSyntax #-}

RenderMidi
William Clements
July 7, 2026

> module PLib.Music.RenderMidi where
>
> import qualified Codec.Midi              as M
> import qualified Control.Monad           as CM
> import Data.IntSet ( IntSet )
> import qualified Data.IntSet             as IntSet
> import qualified Data.Map.Strict         as Map
> import Data.Maybe
> import Data.List
> import qualified Data.Vector.Strict      as VB
> import qualified Data.Vector.Unboxed     as VU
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
>
> simpleAssign           :: SimpleMsg → Maybe NoteMsg
> simpleAssign (SE (t, p, v, i, n))        = Just $ NoteMsg t p v i n Nothing
> simpleAssign (T (_, _))                  = Nothing
>
> simplePair :: [NoteMsg] → [NoteMsg]
> simplePair notes                         = if null notes || IntSet.null ons || IntSet.null offs
>                                              then []
>                                              else matchOffs vNotes ons offs
>   where
>     vNotes                               = VB.fromList notes
>     (ons, offs)                          = IntSet.partition isOn (IntSet.fromRange (0, VB.length vNotes - 1))
>                                              where isOn ix = On == (vNotes VB.! ix).smOnOff
>
> matchOffs              :: VB.Vector NoteMsg → IntSet → IntSet → [NoteMsg]
> matchOffs vec ons offs                   = fst $ IntSet.foldl' accumer ([], offs) ons
>   where
>     accumer (acc, avail) on              = (acc ++ adds, avail')
>       where
>         (adds, avail')                   = matcher avail on
>
>     matcher offsNow on                   = maybe ([], offsNow) consume cand
>       where
>         consume off                      = ([vec VB.! on, vec VB.! off], IntSet.delete off offsNow)
>
>         cands                            = IntSet.filter matches offsNow
>                                              where matches off = confirm (vec VB.! on) (vec VB.! off)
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
> extractNotes           :: M.Midi → IO [NoteMsg]
> extractNotes midi                        = do
>   let seList = midiToEvents midi
>     -- KEEP putStrLn $ unwords ["\n", fName, "seList", show seList]
>         
>   let flatList = concatMap (simplePair . mapMaybe simpleAssign) seList
>     -- KEEP putStrLn $ unwords ["\n", fName, "flatList", show flatList]
>
>   let sorted = sortOn smTime $ zipWith assign flatList [0..]
>                                  where assign sm i = sm {smPairId = Just $ i `div` 2}
>     -- KEEP  putStrLn $ unwords ["\n", fName, "sorted", show sorted]
>   return sorted
>
> type Seed = Int
>
> renderMidi             :: String -> M.Midi -> IO Double
> renderMidi name midi                     = do
>   putStrLn $ unwords [name, "# trax", show $ length midi.tracks]
>   print midi.fileType
>   print midi.timeDiv
>
>   notes                                  <- extractNotes midi
>
>   CM.when (null notes)                   (error "empty song dataset")
>
>   let
>     endTime            :: Double         = fromRational (last notes).smTime
>     numTicks           :: Int            = round $ endTime * 44_100 -- WOX don't hard code
>     nextTick           :: [NoteMsg] → Seed → (Double, Seed)
>     nextTick notes s                      = (0::Double, 0::Seed)
>
>   putStrLn $ unwords ["endTime", show endTime, "numTicks", show numTicks]
>   let completed        :: VU.Vector Double
>                                          = VU.unfoldrExactN numTicks (nextTick notes) 0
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