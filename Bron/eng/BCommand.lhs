> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE UnicodeSyntax #-}

Command
William Clements
May 18, 2026

> module Eng.BCommand (
>         bron ) where
>
> import qualified Control.Monad           as CM
> import Data.Text ( Text )
> import qualified Data.Text               as T
> import qualified Data.Text.IO            as TIO
> import Data.Time ( getZonedTime )
> import qualified Data.Vector.Strict      as VB
> import Eng.GenSpec
> import Eng.ShowResults
> import Eng.ShredFile
> import qualified System.FilePattern.Directory
>                                          as FP

Executive =============================================================================================================

> bron                   :: IO ()
> bron                                     = do
>   timeThen                               ← getZonedTime
>   TIO.putStrLn $ T.show timeThen `T.append` "\n"
>
>   sf2s_                                  ← FP.getDirectoryFilesIgnoreSlow "." ["*.sf2", "*.SF2"] []
>   let sf2s                               = map T.pack sf2s_
>   if null sf2s
>     then TIO.putStrLn "No .sf2 files found."
>     else proceedWith sf2s
>
>   timeNow                                ← getZonedTime
>   TIO.putStrLn $ "\n" `T.append` T.show timeNow
>   TIO.putStrLn "\nThe End"
>
> proceedWith            :: [Text] → IO ()
> proceedWith sf2s                         = do
>   extraction                             ← CM.zipWithM openSoundFontFile [0..] sf2s
>   TIO.putStrLn $ T.unwords [T.show (length extraction), "extracted\n"]
>   let vGenSum                            = VB.map shredFile (VB.fromList extraction)
>   showResults $ rollupGenSums GSRollLevel "<summary>" vGenSum

The End