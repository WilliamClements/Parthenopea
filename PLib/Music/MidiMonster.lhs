> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE ScopedTypeVariables #-}
> {-# LANGUAGE UnicodeSyntax #-}

MidiMonster
William Clements
July 7, 2026

> module PLib.Music.MidiMonster where
>
> import qualified Codec.Midi              as M
> import Control.Monad                     as CM  
> import Data.IntSet ( IntSet )
> import qualified Data.IntSet             as IntSet
> import Data.Maybe
> import Data.List
> import qualified Data.Vector.Strict      as VB
> import qualified Data.Vector.Unboxed     as VU
> import Euterpea.Music
> import PLib.Debug

Play Midi file directly ===============================================================================================
 
> data NEvent = On | Off
>   deriving (Eq, Show, Ord)

> data SimpleMsg = SE (Rational, AbsPitch, Volume, Int, NEvent) |
>               T (Rational, Rational)
>   deriving (Eq, Show)
> instance Ord SimpleMsg where
>     compare (SE (t, _, _, _, _)) (SE (t', _, _, _, _))
>       | t < t' = LT
>       | t > t' = GT
>       | otherwise = EQ
>     compare (T (t, _)) (SE (t', _, _, _, _))
>       | t < t' = LT
>       | t > t' = GT
>       | otherwise = EQ
>     compare (SE (t, _, _, _, _)) (T (t', _))
>       | t < t' = LT
>       | t > t' = GT
>       | otherwise = EQ
>     compare (T (t, _)) (T (t', _))
>       | t < t' = LT
>       | t > t' = GT
>       | otherwise = EQ
>
> data SimplerMsg =
>   SimplerMsg {
>     smTime             :: Rational
>   , smPitch            :: AbsPitch
>   , smVelocity         :: Volume
>   , smInstId           :: Int
>   , smOnOff            :: NEvent
>   , smPairId           :: Maybe Int}
>   deriving (Eq, Ord, Show)
>
> confirmMatch           :: SimplerMsg → SimplerMsg → Bool
> confirmMatch msg1 msg2                   =   smInstId msg1 == smInstId msg2
>                                            && smPitch msg1 == smPitch msg2
>                                            && smOnOff msg1 == On
>                                            && smOnOff msg2 == Off
>
> simpleAssign :: SimpleMsg → Maybe SimplerMsg
> simpleAssign (SE (t, p, v, i, n)) = Just $ SimplerMsg t p v i n Nothing
> simpleAssign (T (_, _)) = Nothing
>
> simplePair :: [SimplerMsg] → [SimplerMsg]
> simplePair msgs                          = if null msgs || IntSet.null ons || IntSet.null offs
>                                              then []
>                                              else matchOffs vec ons offs
>   where
>     vec                                  = VB.fromList msgs
>     ons, offs          :: IntSet
>     (ons, offs)                          = IntSet.partition isOn (IntSet.fromRange (0, VB.length vec - 1))
>                                              where isOn ix = On == (vec VB.! ix).smOnOff
>
> matchOffs :: VB.Vector SimplerMsg → IntSet → IntSet → [SimplerMsg]
> matchOffs vec ons offs                   = fst $ IntSet.foldl' accumer ([], offs) ons
>   where
>     accumer (acc, avail) on              = (acc ++ adds, avail')
>       where
>         (adds, avail')                   = matcher avail on
>
>     matcher offsNow on                   = maybe ([], offsNow) bingo cand
>       where
>         matches off                      = confirmMatch (vec VB.! on) (vec VB.! off)
>         bingo off                        = ([vec VB.! on, vec VB.! off], IntSet.delete off offsNow)
>         cands                            = IntSet.filter matches offsNow
>         cand                             = if IntSet.null cands then Nothing else Just $ IntSet.findMin cands
>
> type UserPatchMap = [(InstrumentName, M.Channel)]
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
> monsterMidi            :: String → M.Midi → IO Double
> monsterMidi name midi                    = do
>   putStrLn fName
>   print midi.fileType
>   print midi.timeDiv
>   let ntrax                              = length midi.tracks
>   putStrLn $ unwords [fName, name, "# trax", show ntrax]
>
>   CM.when (ntrax > 1) (putStrLn "Warning: only first track is processed")
>
>   plumMidi midi
>
>   return 0 -- WOX
>     where
>       fName                              = "monsterMidi"
>
> plumMidi               :: M.Midi -> IO ()
> plumMidi midi                            = do
>     putStrLn fName
>
>     let seList = midiToEvents midi
>     -- KEEP putStrLn $ unwords ["\n", fName, "seList", show seList]
>         
>     let flatList = concatMap (simplePair . mapMaybe simpleAssign) seList
>     -- KEEP putStrLn $ unwords ["\n", fName, "flatList", show flatList]
>
>     let sorted = sortOn smTime $ zipWith assign flatList [0..]
>                                    where assign sm i = sm {smPairId = Just $ i `div` 2}
>    -- KEEP  putStrLn $ unwords ["\n", fName, "sorted", show sorted]
>
>     if (not . null) sorted
>       then plumPlay sorted
>       else error "empty song dataset"
>     where
>       fName                              = "plumMidi"
>
> type Seed = Int
>
> plumPlay :: [SimplerMsg] -> IO ()
> plumPlay msgs
>   | traceIf trace_PP False               = undefined
>   | otherwise                            = do
>   let
>     endTime            :: Double         = fromRational (last msgs).smTime
>     numTicks           :: Int            = round $ endTime * 44_100 -- WOX don't hard code
>     nextTick           :: [SimplerMsg] → Seed → (Double, Seed)
>     nextTick msgs s                      = (0::Double, 0::Seed)
>
>   putStrLn $ unwords ["\n", fName, "endTime", show endTime, "numTicks", show numTicks]
>   let completed        :: VU.Vector Double
>                                          = VU.unfoldrExactN numTicks (nextTick msgs) 0
>   putStrLn $ unwords ["\n", fName, "length completed", show $ VU.length completed]
>   return () -- TODO: implement actual playback of the sorted SimplerMsg list
>   where
>     fName                                = "plumPlay"
>     trace_PP                             = unwords [fName, "msgs", show $ length msgs]
>
> makeUPM :: [InstrumentName] -> UserPatchMap
> makeUPM is = 
>     case elemIndex Percussion is of 
>         Nothing -> zip is ([0..8]++[10..]) -- no percussion
>         Just i -> (is !! i, 9) : 
>                   zip (take i is ++ drop (i+1) is) ([0..8]++[10..])

The End