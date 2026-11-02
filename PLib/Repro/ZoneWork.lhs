> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE TemplateHaskell #-}
> {-# LANGUAGE UnicodeSyntax #-}

ZoneWork
William Clements
October 5, 2026

> module PLib.Repro.ZoneWork where
>
> import Control.Lens
> import qualified Data.Audio              as A
> import Euterpea.Music
> import PLib.Repro.Modulation
> import PLib.SoundFont.Utility

> data FixedDeltas where
>   FixedDeltas          ::
>     {  _fdDelay        :: Double
>      , _fdAttack       :: Double
>      , _fdHold         :: Double} → FixedDeltas
>   deriving (Eq, Show)
> defDeltas              :: FixedDeltas
> defDeltas                                = FixedDeltas 0 0 0
>
> data Decayer where
>   Decayer              ::
>     {  _dyParam        :: Double
>      , _dyDelta        :: Double} → Decayer
>   deriving (Eq, Show)
>
> data Decayers where
>   Decayers             ::
>     {  _dsDecay        :: Decayer
>      , _dsRelease      :: Decayer} → Decayers
>   deriving (Eq, Show)
> defDecayers            :: Decayers
> defDecayers                              = Decayers (Decayer 0 0) (Decayer 0 0)
>
> data DevEnv where
>   DevEnv               ::
>     {  _deEnvType      :: EnvType
>      , _deSusLevel     :: Double
>      , _deFixed        :: FixedDeltas
>      , _deDecayers     :: Decayers
>      , _deKeyUpT       :: Double
>      , _deDropT        :: Double
>      , _deVertices     :: [DevVertex]
>      , _deSegments     :: Segments} → DevEnv
>   deriving (Eq, Show)
> initDevEnv, defDevEnv  :: EnvType → DevEnv
> initDevEnv envType                       = DevEnv envType 0 defDeltas defDecayers 0 0 [] defSegments
> defDevEnv                                = initDevEnv
> getModTriple           :: EnvType → Maybe ModTriple
> getModTriple envType                     =
>   case envType of
>     VolumeEnv                            → Nothing
>     ModulationEnv mt                     → Just mt
>
> data DevConnex where
>   Stack                :: DevConnex
>   Padded               :: Double → DevConnex
>   Fluff                :: DevConnex
>   deriving (Eq, Show)
>
> data DevVertex where
>   DevVertex            ::
>     {  _dvConnex       :: DevConnex
>      , _dvOnsetT       :: Double
>      , _dvDeltaT       :: Double
>      , _dvAmp0         :: Double  
>      , _dvAmp1         :: Double} → DevVertex
>   deriving (Eq, Show)
>
> data DevCutType                          =
>   CutSoft | CutHard
>   deriving (Eq, Show)
>
> data TimeFrame                           =
>   TimeFrame {
>     _tfSecsToPlay      :: Double
>   , _tfLooping         :: Bool}
>   deriving (Eq, Show)
>
> data Segments                            =
>   Segments {
>     _sAmps              :: [Double]
>   , _sDeltaTs           :: [Double]}
>   deriving (Eq, Show)
> defSegments            :: Segments
> defSegments                              = Segments [] []
>
> data AppliedLimits                       =
>   AppliedLimits {
>     rStart             :: !Int
>   , rEnd               :: !Int
>   , rLoopStart         :: !Int
>   , rLoopEnd           :: !Int}
>   deriving (Eq, Show)
> defApplied             :: AppliedLimits
> defApplied                               = AppliedLimits 0 0 0 0

Recon is the reconciliation of sample header and zone.

> data Recon                               =
>   Recon {
>     rSampleMode        :: !A.SampleMode
>   , rSampleRate        :: !Double
>   , rApplied           :: !AppliedLimits
>   , rRootKey           :: !AbsPitch
>   , rTuning            :: !Int
>   , rAttenuation       :: !Double
>   , _rVolAndModEnv     :: (Maybe DevEnv, Maybe DevEnv)
>   , rPitchCorrection   :: Maybe Double
>   , _rM8n              :: Modulation
>   , rEffects           :: Maybe Effects}
>   deriving Eq
>
> makeLenses ''Decayer
> makeLenses ''Decayers
> makeLenses ''DevEnv
> makeLenses ''DevVertex
> makeLenses ''FixedDeltas
> makeLenses ''Recon
> makeLenses ''Segments
> makeLenses ''TimeFrame
>
> getElapsed             :: DevVertex → Double
> getElapsed dv                            =
>   let
>     x                                    = dv ^. dvConnex
>     t                                    = dv ^. dvDeltaT
>     extract            :: DevConnex → Double → Double
>     extract Stack tIn                    = tIn
>     extract (Padded p) tIn               = tIn - p
>     extract Fluff _                      = 0
>   in
>     max minDeltaT (extract x t)

The End