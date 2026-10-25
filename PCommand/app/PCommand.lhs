> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE UnicodeSyntax #-}
>
> module Main where

This implements the main for PCommand.
Midi files found in current directory will be rendered. 
Jingle-list will be rendered also if named in the plus argument.

> import App.Rosters
> import qualified Data.Map.Strict         as Map
> import Data.Text ( Text )
> import qualified Data.Text               as T
> import qualified Data.Text.IO            as TIO
> import Data.Time
> import PLib.Music.SirenWork
> import PLib.SoundFont.Command
> import PLib.SoundFont.Directives
> import System.Environment
>
> command                :: [Text] → Directives → IO ()
> command args dives                       = do
>   either doNormal doError (massage args)
>   where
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
>                                mSongs    = arg0 `Map.lookup` jingleDB
>                              in
>                                case mSongs of
>                                  Nothing                 → Right $ badJingleList arg0
>                                  Just songs              → Left songs
>                            else Right badArgs
>         _              → Right badArgs
>       where
>         arg0           :: Text           = head args
>         char0          :: Char           = T.head arg0
>
>     badArgs                              =
>       "if any command line arguments are given, there must be exactly one and it must begin with plus (+) character"
>     badJingleList arg                    =
>       T.unwords [arg, "not found in", T.show (Map.keys jingleDB)]

Do things we'd rather not talk about ==================================================================================

> main                   :: IO ()
> main                                     = do
>   args                                   ← getArgs
>   utcNow                                 ← getCurrentTime
>   let dives                              =
>         defDirectives
>           {  client                      = "PCommand"
>            , inception                   = utcNow
>            , synthSwitches               = defSynthSwitches{vetEnvelopes = False}
>            , dReportVerbosity            = allOn}
>   command (map T.pack args) dives

The End