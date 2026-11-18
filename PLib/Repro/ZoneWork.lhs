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
> import Data.Text ( Text )
> import qualified Data.Text               as T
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
> data EnvBank                             =
>   EnvBank
>     {  _ebLeft         :: (Maybe DevEnv, Maybe DevEnv)
>      , _ebRight        :: (Maybe DevEnv, Maybe DevEnv)}
>
> data DevEnv where
>   DevEnv               ::
>     {  _deEnvType      :: EnvType
>      , _deSusLevel     :: !Double
>      , _deFixed        :: FixedDeltas
>      , _deDecayers     :: Decayers
>      , _deKeyUpT       :: !Double
>      , _deSustainT     :: !Double
>      , _deDropT        :: !Double
>      , _deVertices     :: [DevVertex]
>      , _deSegments     :: Segments} → DevEnv
>   deriving (Eq, Show)
> initDevEnv, defDevEnv  :: EnvType → DevEnv
> initDevEnv envType                       = DevEnv envType 0 defDeltas defDecayers 0 0 0 [] defSegments
> defDevEnv                                = initDevEnv
> getModTriple           :: EnvType → Maybe ModTriple
> getModTriple envType                     =
>   case envType of
>     VolumeEnv                            → Nothing
>     ModulationEnv mt                     → Just mt
>
> data DevConnex where
>   Stack                :: DevConnex
>   Inferred             :: DevConnex
>   Fluff                :: DevConnex
>   deriving (Eq, Show)
>
> data DevVertex where
>   DevVertex            ::
>     {  _dvWhich        :: !Text
>      , _dvConnex       :: !DevConnex
>      , _dvOnsetT       :: !Double
>      , _dvDeltaT       :: !Double
>      , _dvAmp0         :: !Double  
>      , _dvAmp1         :: !Double} → DevVertex
>   deriving Eq
> instance Show DevVertex where
>   show (DevVertex which connex onset deltaT amp0 amp1)
>                                          =
>     unwords ["DevVertex", show which, show connex, "onset=", show onset, "deltaT=", show deltaT, "amp0=", show amp0, "amp1=", show amp1]
> showVXs                :: [DevVertex] → Text
> showVXs vxs                              = T.concat (map showVX vxs)
>                                              where showVX vx = "\n" `T.append` T.show vx
>
> data DevCutType                          =
>   CutSoft | CutHard
>   deriving (Eq, Show)
>
> data TimeFrame                           =
>   TimeFrame {
>     _tfSecsSampled     :: !Double
>   , _tfLooping         :: !Bool
>   , _tfSecsToPlay      :: !Double}
>   deriving Show
>
> data Segments                            =
>   Segments {
>     _sAmps             :: [Double]
>   , _sDeltaTs          :: [Double]}
>   deriving (Eq, Show)
> defSegments            :: Segments
> defSegments                              = Segments [] []
>
> data AppliedLimits                       =
>   AppliedLimits {
>     _rStart            :: !Int
>   , _rEnd              :: !Int
>   , _rLoopStart        :: !Int
>   , _rLoopEnd          :: !Int}
>   deriving (Eq, Show)
> defApplied             :: AppliedLimits
> defApplied                               = AppliedLimits 0 0 0 0

Recon is the reconciliation of sample header (independent of Instrument) and zone (direct dependent of Instrument),
providing context for rendering.

> data Recon                               =
>   Recon {
>     _rSampleMode       :: !A.SampleMode
>   , _rSampleRate       :: !Double
>   , _rApplied          :: !AppliedLimits
>   , _rRootKey          :: !AbsPitch
>   , _rTuning           :: !Int
>   , _rAttenuation      :: !Double
>   , _rVolAndModEnv     :: (Maybe DevEnv, Maybe DevEnv)
>   , _rPitchCorrection  :: Maybe Double
>   , _rM8n              :: Modulation
>   , _rEffects          :: Maybe Effects}
>   deriving Eq
>
> makeLenses ''AppliedLimits
> makeLenses ''Decayer
> makeLenses ''Decayers
> makeLenses ''DevEnv
> makeLenses ''DevVertex
> makeLenses ''EnvBank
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
>     extract Inferred tIn                 = tIn
>     extract Fluff _                      = 0
>   in
>     max minDeltaT (extract x t)

The End