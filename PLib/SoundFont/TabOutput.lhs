> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE TemplateHaskell #-}
> {-# LANGUAGE UnicodeSyntax #-}

TabOutput
William Clements
September 3, 2026

> module PLib.SoundFont.TabOutput where
>
> import qualified Codec.SoundFont         as F
> import Control.Lens hiding ( element, ix )
> import Data.Array.Unboxed
> import qualified Data.Audio              as A
> import Data.Char
> import Data.Int ( Int8, Int16 )
> import Data.IntMap.Strict ( IntMap )
> import qualified Data.IntMap.Strict      as IntMap
> import Data.Map.Strict (Map)
> import qualified Data.Map.Strict         as Map
> import Data.Set (Set)
> import qualified Data.Set                as Set
> import Data.Maybe
> import Data.Text ( Text )
> import qualified Data.Text               as T
> import qualified Data.Text.IO            as TIO
> import qualified Data.Vector.Strict      as VB
  
Provide tabular output services =======================================================================================

> data TabItself                           =
>   TabItself {
>     tiLines            :: [Text]
>   , tiConstructs       :: [TabConstruct]
>   , tiRows             :: [TabRow]}
>   deriving (Eq, Show)
>
> data TabConstruct                        =
>   AddCaption Int Text Text
>   | LinkToCaption Int Text
>   deriving (Eq, Show)
>
> data TabCell                             =
>   ColumnPair { cpLeft :: Int, cpRight :: Int } deriving (Eq, Show)
>
> data TabRow                              =
>   TabRow { trMarking :: Int, trCells :: [TabCell] }
>   deriving (Eq, Show)

The End