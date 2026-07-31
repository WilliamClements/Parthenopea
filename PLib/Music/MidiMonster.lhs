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
> import qualified Data.Map.Strict         as Map
> import Euterpea.Music
> import PLib.Music.Siren

Conversion functions between midi file path and Song ==================================================================
 
> monsterMidi            :: M.Midi → IO Song
> monsterMidi midi                         = do
>   putStrLn "monsterMidi"
>   print midi.fileType
>   print midi.timeDiv
>   let ntrax                              = length midi.tracks
>   putStrLn $ unwords [fName, "# trax", show ntrax]
>   CM.when (ntrax > 1) (putStrLn "Warning: only first track is processed")
>   return $ Song "shit" (rest 0) Map.empty (Right midi)
>     where
>       fName                              = "monsterMidi"
> {-
>   let midi                               = case midi_ of
>                                              Left err → error err
>                                              Right m  → m
>   putStrLn ""
>   print path
>   print midi.fileType
>   print midi.timeDiv
>   let trax                               = length midi.tracks
>   print trax
>   CM.when (trax > 1) (putStrLn "Warning: only first track is processed")
>
>   let track0                             = head midi.tracks
>   print $ length track0
>   
>   mapM_ monster track0
>
>   let trackOut                           = concatMap (uncurry histo) track0
>   print trackOut
>   let song                               = fromMidi midi
>   print $ dur song
>   print $ dur song
>   return $ Song (removeExtension path) (rest 0) Map.empty midi_
>   where
>     monster :: (Int, M.Message) → IO ()
>     monster (dt, msg)                    = do
>       putStrLn $ show dt ++ ": " ++ show msg
>     histo :: Int → M.Message → [String]
>     histo _ msg                          =
>       let
>         ch                               = case msg of
>           M.InstrumentName name          → [name]
>           _                              → []
>       in
>         ch
> -}

The End