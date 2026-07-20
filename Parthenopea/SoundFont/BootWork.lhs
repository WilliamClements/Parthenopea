> {-# LANGUAGE NumericUnderscores #-}
> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE ScopedTypeVariables #-}
> {-# LANGUAGE TemplateHaskell #-}
> {-# LANGUAGE UnicodeSyntax #-}

BootWork
William Clements
January 21, 2025

> module Parthenopea.SoundFont.BootWork where
>
> import qualified Codec.SoundFont         as F
> import Control.Lens hiding ( element )
> import qualified Data.IntMap.Lazy as LazyI
> import Data.IntMap.Strict ( IntMap )
> import qualified Data.IntMap.Strict      as IntMap
> import Data.IntSet ( IntSet )
> import qualified Data.IntSet             as IntSet
> import Data.Map.Strict (Map)
> import qualified Data.Map.Strict         as Map
> import Parthenopea.Repro.Smashing
> import Parthenopea.Repro.Zone
> import Parthenopea.SoundFont.Directives
> import Parthenopea.SoundFont.Scoring
> import Parthenopea.SoundFont.SFSpec
  
Garden an instrument collection =======================================================================================

> data InstZoneRecord                      =
>   InstZoneRecord {
>     zswFile            :: !Int
>   , zswInst            :: !Int
>   , zswChanges         :: ChangeName F.Inst
>   , zsSmashup          :: Maybe (Smashing Word)}
>
> data Pairing                             =
>   Pairing {
>     _fwSamplePairings  :: IntMap Int                   {- [SampleIndex → SampleIndex]            -}
>   , _fwDirtyZs         :: IntMap IntSet}
>   deriving Show
> defPairing             :: Pairing
> defPairing                               =
>   Pairing
>     IntMap.empty 
>     IntMap.empty
> makeLenses ''Pairing
>
> data FileWork                            =
>   FileWork {
>     _fwDirectives      :: Directives
>   , _fwZRecs           :: IntMap InstZoneRecord        {- [InstIndex → zrec]                     -}
>   , _fwPreZones        :: LazyI.IntMap PreZone         {- [BagIndex → pz]                        -}
>
>   , _fwZoneOwners      :: IntMap IntSet                {- [InstIndex → [BagIndex]]               -}
>   , _fwZoneCrossing    :: IntMap IntSet                {- [InstIndex → [BagIndex]]               -}
>
>   , _fwPreSamples      :: Map PreSampleKey PreSample
>   , _fwPerInstruments  :: Map PerGMKey PerInstrument
>   , _fwMatches         :: Matches
>   , _fwPairing         :: Pairing
>   , _fwDirtyIs         :: IntSet                       {- [InstIndex]                            -}
>   , _fwDispositions    :: ResultDispositions}
> defFileWork            :: Directives → FileWork
> defFileWork dives                        =
>   FileWork
>    dives 
>    IntMap.empty
>    LazyI.empty
>    IntMap.empty 
>    IntMap.empty
>    Map.empty
>    Map.empty
>    defMatches
>    defPairing
>    IntSet.empty
>    virginrd
> makeLenses ''FileWork
> instance Show FileWork where
>   show fw                                =
>     unwords [  "FileWork"
>              , show (length (fw ^. fwZRecs)), "=#zrecs"
>              , show (length (fw ^. fwPerInstruments)), "=#cached"
>              , show (fw ^. fwDispositions)]

The End