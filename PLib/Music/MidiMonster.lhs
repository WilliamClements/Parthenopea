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
> import Data.List
> import qualified Data.Map.Strict         as Map
> import Euterpea.Music
> import PLib.Music.Siren

Play Midi file directly================================================================================================
 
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
> type UserPatchMap = [(InstrumentName, M.Channel)]
>
> addTrackTicks :: Int -> [(M.Ticks, a)] -> [(M.Ticks, a)]
> addTrackTicks _ [] = []
> addTrackTicks sum ((t,x):ts) = (t+sum,x) : addTrackTicks (t+sum) ts
>
> applyTD :: M.TimeDiv -> SimpleMsg -> SimpleMsg
> applyTD tdw x = 
>     case x of T(t,i) -> T(fixT tdw t, i) 
>               SE(t,p,v,i,e) -> SE(fixT tdw t, p, v, i, e) where
>
> fixT tdw t = 
>     case tdw of M.TicksPerBeat td -> t / (fromIntegral td * 4)
>                 M.TicksPerSecond fps tpf -> t / fromIntegral (fps * tpf)
>
> midiToEvents :: M.Midi -> [[SimpleMsg]]
> midiToEvents m = 
>     let ts = map (simplifyTrack 0 . addTrackTicks 0) (M.tracks m)
>         distributeTempos :: [[SimpleMsg]] -> [[SimpleMsg]]
>         distributeTempos tracks = if length tracks > 1
>                                     then map (sort . (head tracks ++)) (tail tracks)
>                                     else tracks -- must be a single-track file with embedded tempo changes.
>     in  distributeTempos $ map (map (applyTD $ M.timeDiv m)) ts where 
>   simplifyTrack :: Int -> [(M.Ticks, M.Message)] -> [SimpleMsg]
>   simplifyTrack _ [] = []
>   simplifyTrack icur ((t,m):ts) = 
>     case m of (M.NoteOn _ p v) -> 
>                   SE (fromIntegral t, p, v, icur, if v > 0 then On else Off) : simplifyTrack icur ts
>               (M.NoteOff _ p v) -> 
>                   SE (fromIntegral t, p, v, icur, Off) : simplifyTrack icur ts
>               (M.ProgramChange c p) -> simplifyTrack (if c==9 then (-1) else p) ts 
>               (M.TempoChange x) -> T (fromIntegral t, fromIntegral x) : simplifyTrack icur ts
>               _ -> simplifyTrack icur ts 
>
> getInstrument ((SE(_,_,_,i,_)):_) = i
> getInstrument ((T _) : xs) = getInstrument xs
> getInstrument [] = -1 -- No instrument assigned
>
> monsterMidi            :: String → M.Midi → IO Song
> monsterMidi name midi                    = do
>   putStrLn fName
>   print midi.fileType
>   print midi.timeDiv
>   let ntrax                              = length midi.tracks
>   putStrLn $ unwords [fName, "# trax", show ntrax]
>   CM.when (ntrax > 1) (putStrLn "Warning: only first track is processed")
>   return $ Song name (rest 0) Map.empty (Right midi)
>     where
>       fName                              = "monsterMidi"
>
> {-
> fromMidi :: M.Midi -> Music1
> fromMidi m = 
>     let seList = midiToEvents m
>         iNums = filter (>0) $ map getInstrument seList
>         upm = makeUPM $ map toEnum iNums
>     in  mMap (\(p,v) -> (p, [Volume v])) $ eventsToMusic seList
> -}
>
> makeUPM :: [InstrumentName] -> UserPatchMap
> makeUPM is = 
>     case elemIndex Percussion is of 
>         Nothing -> zip is ([0..8]++[10..]) -- no percussion
>         Just i -> (is !! i, 9) : 
>                   zip (take i is ++ drop (i+1) is) ([0..8]++[10..])

The End