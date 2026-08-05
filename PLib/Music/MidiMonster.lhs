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
> import Euterpea.Music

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
> confirmSimpler         :: SimplerMsg → SimplerMsg → Bool
> confirmSimpler msg1 msg2                 = smInstId msg1 == smInstId msg2
>                                            && smPitch msg1 == smPitch msg2
>                                            && smOnOff msg1 == Off
>                                            && smOnOff msg2 == On
>
> simpleAssign :: SimpleMsg → Maybe SimplerMsg
> simpleAssign (SE (t, p, v, i, n)) = Just $ SimplerMsg t p v i n Nothing
> simpleAssign (T (_, _)) = Nothing
>
> simplePair :: [SimplerMsg] → [SimplerMsg]
> simplePair msgs = if null msgs || IntSet.null ons || IntSet.null offs then [] else matchOffs vec ons offs
>   where
>     vec                                  = VB.fromList msgs
>     ons, offs          :: IntSet
>     (ons, offs)                          = IntSet.partition isOn (IntSet.fromRange (0, VB.length vec - 1))
>                                              where isOn ix = On == (vec VB.! ix).smOnOff
>
> matchOffs :: VB.Vector SimplerMsg → IntSet → IntSet → [SimplerMsg]
> matchOffs vec ons offs = fst folded
>   where
>     folded                               = IntSet.foldl' accumer ([], offs) ons
>
>     accumer (acc, avail) on              = (acc ++ adds, avail')
>       where
>         (adds, avail')                   = matcher avail on
>
>     matcher offsNow on                   = maybe ([], offsNow) bingo cand
>       where
>         matchkes off                     = confirmSimpler (vec VB.! on) (vec VB.! off)
>         bingo off                        = ([smOn, vec VB.! off], IntSet.delete off offsNow)
>
>         smOn                             = vec VB.! on
>         cands                            = IntSet.filter matchkes offsNow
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
> getInstrument ((SE(_,_,_,i,_)):_) = i
> getInstrument ((T _) : xs) = getInstrument xs
> getInstrument [] = -1 -- No instrument assigned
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
>     let seList = midiToEvents midi
>     putStrLn $ unwords ["\n", fName, "seList", show seList]
>         
>     let flatList = concatMap (simplePair . mapMaybe simpleAssign) seList
>     putStrLn $ unwords ["\n", fName, "flatList", show flatList]
>
>     let sorted = sortOn smTime $ zipWith assign flatList [0..]
>                                    where assign sm i = sm {smPairId = Just $ i `div` 2}
>     putStrLn $ unwords ["\n", fName, "sorted", show sorted]
>
>     plumPlay sorted
>     where
>       fName                              = "plumMidi"
>
> plumPlay :: [SimplerMsg] -> IO ()
> plumPlay msgs                            =
>   let
>     endTime            :: Double         = fromRational (last msgs).smTime
>     numTicks           :: Int            = round $ endTime * 44_100 -- WOX don't hard code
>   in do
>     putStrLn $ unwords ["\n", fName, "endTime", show endTime, "numTicks", show numTicks]
>     return () -- TODO: implement actual playback of the sorted SimplerMsg list
>   where
>     fName                                = "plumPlay"
>
> makeUPM :: [InstrumentName] -> UserPatchMap
> makeUPM is = 
>     case elemIndex Percussion is of 
>         Nothing -> zip is ([0..8]++[10..]) -- no percussion
>         Just i -> (is !! i, 9) : 
>                   zip (take i is ++ drop (i+1) is) ([0..8]++[10..])

The End