> {-# LANGUAGE TemplateHaskell #-}
> {-# LANGUAGE UnicodeSyntax #-}

EnvelopesWork
William Clements
July 31, 2026

> module PLib.Repro.EnvelopesWork (
>          eePostT
>        , eeReleaseT
>        , eeTargetT
>        , EnvelopeExtras(..)
>        , fAttackT
>        , fDecayT
>        , fDelayT
>        , FEnvelope(..)
>        , fExtras
>        , fiDone
>        , fiFun
>        , fHoldT
>        , fiEnvWork
>        , FIterate(..)
>        , fModTriple
>        , fSustainLevel
>        , fSustainT
>        , tfLooping
>        , tfSecsScored
>        , tfSecsToPlay
>        , TimeFrame(..) ) where
>
> import Control.Lens hiding ( element, strict )
> import PLib.SoundFont.Utility
  
> data TimeFrame                           =
>   TimeFrame {
>     _tfSecsSampled     :: Double
>   , _tfSecsScored      :: Double
>   , _tfSecsToPlay      :: Double
>   , _tfLooping         :: Bool} deriving (Eq, Show)
> data EnvelopeExtras                      =
>   EnvelopeExtras {
>     _eeTargetT         :: Double
>   , _eeReleaseT        :: Double
>   , _eePostT           :: Double} deriving (Eq, Show)
> data FEnvelope                           =
>   FEnvelope {
>     _fExtras           :: Maybe EnvelopeExtras
>   , _fSustainLevel     :: Double
>   , _fModTriple        :: Maybe ModTriple
>
>   , _fDelayT           :: Double
>   , _fAttackT          :: Double
>   , _fHoldT            :: Double
>   , _fDecayT           :: Double
>   , _fSustainT         :: Double}
>   deriving (Eq, Show)
> data FIterate                            =
>   FIterate {
>     _fiFun             :: FIterate → FIterate
>   , _fiEnvWork         :: FEnvelope
>   , _fiDone            :: Bool}
>
> makeLenses ''TimeFrame
> makeLenses ''EnvelopeExtras
> makeLenses ''FEnvelope
> makeLenses ''FIterate

The End