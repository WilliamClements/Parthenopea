> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE UnicodeSyntax #-}

TabOutput
William Clements
September 3, 2026

> module PLib.SoundFont.TabOutput where
>
> import Data.Text ( Text )
  
Provide tabular output services =======================================================================================

> data TabConstruct where
>   OpenLine             :: Text → TabConstruct
>   AddCaption           :: Int → Text → TabConstruct
>   LinkToCaption        :: Text → TabConstruct
>   deriving (Eq, Show)
>
> data TabItself                           =
>   TabItself {
>     tiLines            :: [Text]
>   , tiConstructs       :: [TabConstruct]
>   , tiRows             :: [Text]}
>   deriving (Eq, Show)
>
> formTab                :: [Text] → [TabConstruct] → [Text] → TabItself
> formTab ts _                             = TabItself ts [OpenLine "formTab"]

The End