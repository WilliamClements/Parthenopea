> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE ScopedTypeVariables #-}
> {-# LANGUAGE UnicodeSyntax #-}

MidiMonster
William Clements
July 7, 2026

> module Parthenopea.Music.MidiMonster where
>
> import qualified Codec.Midi              as M
> import Control.Monad                     as CM  
> import qualified Data.Map.Strict         as Map
> import Euterpea.IO.MIDI ( fromMidi )
> import Euterpea.Music
> import Parthenopea.Music.Siren

Conversion functions between midi file path and Song ==================================================================
 
> monsterMidi            :: FilePath → IO Song
> monsterMidi path                         = do
>   midi_                                  ← M.importFile path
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
>   return $ Song (removeExtension path) (rest 0) Map.empty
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
>     removeExtension fp                   =
>       let
>         fpRev                            = reverse fp
>         fpRev'                           = dropWhile (/= '.') fpRev
>         fpRev''                          = if null fpRev'
>                                              then fpRev
>                                              else drop 1 fpRev'
>       in
>         if null fp
>           then error "missing path"
>           else reverse fpRev''

The End