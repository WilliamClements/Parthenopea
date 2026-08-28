> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE UnicodeSyntax #-}

Command
William Clements
May 18, 2026

> module Eng.BCommand (
>         bron ) where
>
> import qualified Control.Monad           as CM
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
>   putStrLn $ show timeThen ++ "\n"
>
>   sf2s                                   ← FP.getDirectoryFilesIgnoreSlow "." ["*.sf2", "*.SF2"] []
>   if null sf2s
>     then putStrLn "No .sf2 files found."
>     else proceedWith sf2s
>
>   timeNow                                ← getZonedTime
>   putStrLn $ "\n" ++ show timeNow
>   putStrLn "\nThe End"
>
> proceedWith            :: [FilePath] → IO ()
> proceedWith sf2s                         = do
>   extraction                             ← CM.zipWithM openSoundFontFile [0..] sf2s
>   putStrLn $ unwords [show (length extraction), "extracted\n"]
>   let vGenSum                            = VB.map shredFile (VB.fromList extraction)
>   showResults $ rollupGenSums GSRollLevel "<summary>" vGenSum

The End