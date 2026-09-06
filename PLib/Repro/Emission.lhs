> {-# LANGUAGE UnicodeSyntax #-}

Emission
William Clements
November 9, 2023

> module PLib.Repro.Emission (
>           bracks
>         , closingRemarks
>         , comma
>         , commaOrNot
>         , Emission(..)
>         , emitComment
>         , emitDefault
>         , emitFields
>         , emitLine
>         , emitNextComment
>         , emitShowL
>         , emitShowR
>         , fillFieldL
>         , fillFieldR
>         , openingRemarks
>         , parens
>         , reap
>         , reapEmissions
>         , theEnd
>         , writeFileBySections ) where
>
> import Data.List ( singleton )
> import Data.Text ( Text )
> import qualified Data.Text               as T
> import qualified Data.Text.IO            as TIO
> import Data.Time ( ZonedTime )
> import PLib.SoundFont.Utility ( formatDiffTime )

Emission capability ===================================================================================================

Quick & dirty way to format strings into tabular form

> data Emission                            = 
>     ToFieldL String Int
>   | ToFieldR String Int
>   | Unblocked String
>   | Blanks Int
>   | Empty 
>   | EndOfLine
>   deriving (Eq, Ord, Show)
>
> makeString             :: Emission → String
> makeString em                            =
>   case em of
>     ToFieldL str sz    → if len > sz then error $ unwords ["overflowL", show sz, show len, show str]
>                                      else fillFieldL sz str
>       where
>         len                              = length str
>     ToFieldR str sz    → if len > sz then error $ unwords ["overflowR", show sz, show len, show str]
>                                      else fillFieldR sz str
>       where
>         len                              = length str
>     Unblocked str      → str
>     Blanks sz          → replicate sz ' '
>     Empty              → ""
>     EndOfLine          → "\n"
>
> emitLine               :: [Emission] → [Emission]
> emitLine ex                              = singleton literate ++ ex ++ singleton EndOfLine
>
> commaOrNot             :: Int → Emission
> commaOrNot nth                           =
>   if nth == 0
>     then ToFieldL ""  2
>     else ToFieldL "," 2
>
> emitFields             :: [(Int, Maybe String)] → [Emission]
> emitFields                               = concatMap (uncurry fun)
>   where
>     fun                :: Int → Maybe String → [Emission]
>     fun sz                               = maybe [Blanks sz] (toField sz)
>                                              where toField sz str = [ToFieldL str sz]
>
> parens                 :: [Emission] → [Emission]
> parens ex                                = [Unblocked "("] ++ ex ++ [Unblocked ")"]
>
> bracks                 :: [Emission] → [Emission]
> bracks ex                                = [Unblocked "["] ++ ex ++ [Unblocked "]"]
>
> comma, literate        :: Emission
> comma                                    = Unblocked ", "
> literate                                 = ToFieldL ">" 2
>
> emitComment            :: [Emission] → [Emission]
> emitComment ex                           = [EndOfLine] ++ ex ++ [EndOfLine, EndOfLine]
>
> emitNextComment        :: [Emission] → [Emission]
> emitNextComment ex                       = ex ++ [EndOfLine, EndOfLine]
>
> emitShowL              :: (Show a) ⇒ a → Int → Emission
> emitShowL item                           = ToFieldL (show item)
>
> emitShowR              :: (Show a) ⇒ a → Int → Emission
> emitShowR item                           = ToFieldR (show item)
>
> emitDefault            :: (Show a) ⇒ a → Emission
> emitDefault item                         = Unblocked (show item)
>
> fillFieldL             :: Int → String → String
> fillFieldL fieldSz str                   = str ++ safeReplicate (length str) fieldSz ' '
>
> fillFieldR             :: Int → String → String
> fillFieldR fieldSz str                   = safeReplicate (length str) fieldSz ' ' ++ str
>
> safeReplicate          :: Int → Int → Char → String
> safeReplicate sz maxSz                   = replicate (maxSz - sz)
>
> theEnd                 :: [Emission]
> theEnd                                   = [EndOfLine, EndOfLine, Unblocked "The End", EndOfLine]
>
> writeFileBySections    :: Text → [[Emission]] → IO ()
> writeFileBySections fp eSections         = do
>   mapM_ (appendFile (T.unpack fp) . reapEmissions) eSections
>
> openingRemarks         :: ZonedTime → [Emission]
> openingRemarks tNow                      = [Unblocked $ show tNow, EndOfLine, EndOfLine] 
>
> closingRemarks         :: ZonedTime → ZonedTime → [Emission]
> closingRemarks tLater tEarlier           =
>   let
>     str                                  = T.unpack $ formatDiffTime tLater tEarlier
>   in
>     [EndOfLine, Unblocked "Elapsed: ", Unblocked str] ++ theEnd

String synthesis and output ===========================================================================================

> reapEmissions          :: [Emission] → String
> reapEmissions                            = concatMap makeString
>
> reap                   :: [Emission] → IO ()
> reap es                                  = TIO.putStr $ T.pack $ reapEmissions es

The End