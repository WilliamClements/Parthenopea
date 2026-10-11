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
>      , _dsSustain      :: Decayer
>      , _dsRelease      :: Decayer} → Decayers
>   deriving (Eq, Show)
> defDecayers            :: Decayers
> defDecayers                              = Decayers (Decayer 0 0) (Decayer 0 0) (Decayer 0 0)
>
> data DevEnv where
>   DevEnv               ::
>     {  _deEnvType      :: EnvType
>      , _deModTriple    :: Maybe ModTriple
>      , _deFixed        :: FixedDeltas
>      , _deDecayers     :: Decayers
>      , _deKeyUpT       :: Double
>      , _deDropT        :: Double} → DevEnv
>   deriving (Eq, Show)
> initDevEnv, defDevEnv  :: EnvType → DevEnv
> initDevEnv envType                       = DevEnv envType Nothing defDeltas defDecayers 0 0
> defDevEnv                                = initDevEnv
>
> data TimeFrame                           =
>   TimeFrame {
>     _tfSecsToPlay      :: Double
>   , _tfLooping         :: Bool}
>   deriving (Eq, Show)
>
> data Segments                            =
>   Segments {
>     sAmps              :: [Double]
>   , sDeltaTs           :: [Double]} deriving Show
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
>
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
>   , rM8n               :: Modulation
>   , rEffects           :: Maybe Effects}
>   deriving Eq
>
> makeLenses ''Decayer
> makeLenses ''Decayers
> makeLenses ''DevEnv
> makeLenses ''FixedDeltas
> makeLenses ''Recon
> makeLenses ''TimeFrame

The End
