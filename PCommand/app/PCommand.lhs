> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE UnicodeSyntax #-}
>
> module Main where

This implements the main for PCommand.
Midi files found in current directory will be rendered. 
Jingle-list will be rendered also if named in the plus argument.

> import App.Rosters
> import Data.Map.Strict ( Map )
> import qualified Data.Map.Strict         as Map
> import Data.Maybe
> import Data.Text ( Text )
> import qualified Data.Text               as T
> import qualified Data.Text.IO            as TIO
> import PLib.Music.SirenWork
> import PLib.SoundFont.Command
> import PLib.SoundFont.Directives
> import System.Environment
>
> main                   :: IO ()
> main                                     = do
>   args_                :: [String]       ← getArgs
>   let args             :: [Text]         = map T.pack args_
>   either doNormal doError (massage args)
>   where
>     sw                                   = defDirectives.synthSwitches
>     dives                                =
>       defDirectives
>         {   client                       = "PCommand"
>           , dReportVerbosity             = allOn
>           , useMonsterMidi               = True
>           , synthSwitches                = sw} -- e.g. {useReverb = False}}
>
>     jingleDB           :: Map Text [Song]
>     jingleDB                             = makeJingleDB dives
>
>     doNormal                             = batchProcessor dives
>     doError                              = TIO.putStrLn
>
>     massage            :: [Text] → Either [Song] Text
>     massage args                         =
>       case length args of
>         0              → Left []
>         1              → if char0 == '+'
>                            then
>                              let
>                                mSongs    = head args `Map.lookup` jingleDB
>                              in
>                                case mSongs of
>                                  Nothing                 → Right $ badJingleList $ head args
>                                  Just songs              → Left songs
>                            else Right badArgs
>         _              → Right badArgs
>       where
>         arg0           :: Text           = head args
>         muncons                          = T.uncons arg0
>         (char0, _)                       = fromJust muncons
>
>     badArgs                              =
>       "if any command line arguments are given, there must be exactly one and it must begin with plus (+) character"
>     badJingleList arg                    =
>       T.unwords [arg, "not found in", T.show (Map.keys jingleDB)]
