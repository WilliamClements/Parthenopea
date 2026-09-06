> {-# LANGUAGE NumericUnderscores #-}
> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE ScopedTypeVariables #-}
> {-# LANGUAGE TemplateHaskell #-}
> {-# LANGUAGE UnicodeSyntax #-}

BootWork
William Clements
July 20, 2026

> module PLib.SoundFont.BootWork where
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
> import Data.Text ( Text )
> import PLib.Repro.Smashing
> import PLib.Repro.Zone
> import PLib.SoundFont.Directives
> import PLib.SoundFont.Scoring
> import PLib.SoundFont.SFSpec
  
Garden an instrument collection =======================================================================================

> data InstZoneRecord                      =
>   InstZoneRecord {
>     zswFile            :: !Int
>   , zswInst            :: !Int
>   , zswChanges         :: ChangeName F.Inst
>   , zsSmashup          :: Maybe (Smashing Word)}
> instance Show InstZoneRecord where
>   show zrec                              =
>     unwords ["InstZoneRecord", show (zrec.zswFile, zrec.zswInst)]
> makeZRec               :: PerGMKey → ChangeName F.Inst → InstZoneRecord
> makeZRec pergm changes                   =
>   InstZoneRecord 
>     pergm.pgkwFile 
>     (fromIntegral pergm.pgkwInst)
>     changes Nothing
> instKey                :: InstZoneRecord → PerGMKey
> instKey zrec                             = stdPerGMKey zrec.zswFile zrec.zswInst
>
> data Pairing                             =
>   Pairing {
>     _fwSamplePairings  :: IntMap Int                   {- [SampleIndex → SampleIndex]            -}
>   , _fwDirtyZs         :: IntMap IntSet}               {- [InstIndex → [BagIndex]]               -}
>   deriving Show
> defPairing             :: Pairing
> defPairing                               =
>   Pairing
>     IntMap.empty 
>     IntMap.empty
>
> data PairingSlot                         =
>   PairingSlot {
>     psInst             :: Maybe Word
>   , psKeyRange         :: !(Word, Word)
>   , psVelRange         :: !(Word, Word)}
>   deriving (Eq, Ord, Show)
>
> data PairsSurvey                         =
>   PairsSurvey {
>     _psUnpaired        :: IntSet                       {- [BagIndex]                             -}
>   , _psPaired          :: IntMap Int                   {- [BagIndex → BagIndex]                  -}
>   , _psDispos          :: ResultDispositions
>   , psTasks            :: [(Text, PairsSurvey → IntMap Int)]}

> data FileWork                            =
>   FileWork {
>     _fwDirectives      :: Directives
>   , _fwZRecs           :: LazyI InstZoneRecord         {- [InstIndex → zrec]                     -}
>   , _fwPreZones        :: LazyI PreZone                {- [BagIndex → pz]                        -}
>
>   , _fwZoneOwners      :: IntMap IntSet                {- [InstIndex → [BagIndex]]               -}
>   , _fwZoneCrossing    :: IntMap IntSet                {- [InstIndex → [BagIndex]]               -}
>
>   , _fwPreSamples      :: Map PreSampleKey PreSample
>   , _fwPerInstruments  :: Map PerGMKey PerInstrument
>   , _fwMatches         :: Matches
>   , _fwPairing         :: Pairing
>   , _fwDirtyIs         :: IntSet                       {- [InstIndex]                            -}
>   , _fwRd              :: ResultDispositions}
> defFileWork            :: Directives → FileWork
> defFileWork dives                        =
>   FileWork
>    dives 
>    LazyI.empty
>    LazyI.empty
>    IntMap.empty 
>    IntMap.empty
>    Map.empty
>    Map.empty
>    defMatches
>    defPairing
>    IntSet.empty
>    virginrd
> data FileSurvey                          =
>   FileSurvey {
>     _sPreZones         :: LazyI PreZone
>   , _sPerInstruments   :: Map PerGMKey PerInstrument
>   , _sMatches          :: Matches
>   , _sDispositions     :: ResultDispositions}
> defSurvey                                =
>   FileSurvey
>     LazyI.empty
>     Map.empty
>     defMatches
>     virginrd
> makeLenses ''FileSurvey
> makeLenses ''FileWork
> makeLenses ''Pairing
> makeLenses ''PairsSurvey
>
> reduceFileWork         :: FileWork → FileSurvey
> reduceFileWork fWork                     =
>   FileSurvey
>     (fWork ^. fwPreZones)
>     (fWork ^. fwPerInstruments)
>     (fWork ^. fwMatches)
>     (fWork ^. fwRd)
>
> data SFFileBoot                          =
>   SFFileBoot {
>     zWordFBoot         :: !Int
>   , zFilename          :: Text
>   , zFileArrays        :: FileArrays
>   , zPreZonesBoot      :: LazyI PreZone
>   , zSquirrelDB        :: SampleArrays}
>
> data SFFileRuntime                       =
>   SFFileRuntime {
>     zWordFRuntime      :: !Int
>   , zPerInstrument     :: IntMap PerInstrument
>   , zPreZonesRuntime   :: LazyI PreZone
>   , zSampleDB          :: SampleArrays}

The End