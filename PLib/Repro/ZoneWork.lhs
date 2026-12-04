> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE TemplateHaskell #-}
> {-# LANGUAGE UnicodeSyntax #-}

ZoneWork
William Clements
October 5, 2026

> module PLib.Repro.ZoneWork where
>
> import qualified Data.Audio              as A
> import Data.Text ( Text )
> import qualified Data.Text               as T
> import Euterpea.Music
> import Optics.TH
> import PLib.Repro.Modulation
> import PLib.SoundFont.SFSpec
> import PLib.SoundFont.Utility

> data FixedDeltas where
>   FixedDeltas          ::
>     {  _fdDelay        :: !Double
>      , _fdAttack       :: !Double
>      , _fdHold         :: !Double} → FixedDeltas
>   deriving (Eq, Show)
> defDeltas              :: FixedDeltas
> defDeltas                                = FixedDeltas 0 0 0
>
> type DecayRate                           = Double
> calcDecayerTime        :: DecayRate → Double → Double
> calcDecayerTime drate ampDrop            = max minUseful (drate * ampDrop)
>
> data Decayers where
>   Decayers             ::
>     {  _dsDecay        :: DecayRate
>      , _dsRelease      :: DecayRate} → Decayers
>   deriving (Eq, Show)
> defDecayers            :: Decayers
> defDecayers                              = Decayers 0 0
>
> data EnvBank                             =
>   EnvBank
>     {  _ebLeft         :: (Maybe DevEnv, Maybe DevEnv)
>      , _ebRight        :: (Maybe DevEnv, Maybe DevEnv)}
>
> data DevEnv where
>   DevEnv               ::
>     {  _deEnvType      :: EnvType
>      , _dePreZoneKey   :: PreZoneKey
>      , _deSusLevel     :: !Double
>      , _deFixed        :: FixedDeltas
>      , _deDecayers     :: Decayers
>      , _deKeyUpT       :: !Double
>      , _deSustainT     :: !Double
>      , _deDropT        :: !Double
>      , _deVertices     :: [DevVertex]
>      , _deSegments     :: Segments} → DevEnv
>   deriving (Eq, Show)
> initDevEnv, defDevEnv  :: EnvType → PreZoneKey → DevEnv
> initDevEnv envType pzk                    = 
>   DevEnv
>     envType pzk 0
>     defDeltas defDecayers 0 0 0 [] defSegments
> defDevEnv                                = initDevEnv
> getModTriple           :: EnvType → Maybe ModTriple
> getModTriple envType                     =
>   case envType of
>     VolumeEnv                            → Nothing
>     ModulationEnv mt                     → Just mt
>
> data DevCx where
>   Stack                :: DevCx
>   Inferred             :: DevCx
>   Fluff                :: DevCx
>   deriving (Eq, Show)
>
> data DevVertex where
>   DevVertex            ::
>     {  _dvWhich        :: !Text
>      , _dvCx           :: !DevCx
>      , _dvOnsetT       :: !Double
>      , _dvDeltaT       :: !(Maybe Double)
>      , _dvAmp0         :: !Double  
>      , _dvAmp1         :: !Double} → DevVertex
>   deriving Eq
> instance Show DevVertex where
>   show (DevVertex which cx onset deltaT amp0 amp1)
>                                          =
>     unwords ["DevVertex", show which, show cx
>                         , "onset="  , show onset
>                         , "deltaT=" , show deltaT, "amp0=", show amp0, "amp1=", show amp1]
> showVXs                :: [DevVertex] → Text
> showVXs vxs                              = "\n" `T.append` T.concat rows
>   where
>     rows               :: [Text]         = map showVX vxs
>     weights                              = [10, 10] ++ repeat 25
>     showVX             :: DevVertex → Text
>     showVX (DevVertex which cx onset deltaT amp0 amp1)
>                                          =
>       let
>         texts                            =
>           [which, T.show cx, T.show onset, T.show deltaT, T.show amp0, T.show amp1]
>         fields                           = zipWith render weights texts
>                                              where render weight = T.justifyLeft weight ' '
>       in
>         T.concat (fields ++ ["\n"])
>
> showSegments           :: Segments → Text
> showSegments (Segments amps_ deltaTs_)   =
>   let
>     amps                                 = map (roundBy 100 . (* 1000)) amps_
>     deltaTs                              = map (roundBy 100 . (* 1000)) deltaTs_
>   in
>       "\n" `T.append` T.concat (map (T.justifyLeft 10 ' ' . T.show) amps) `T.append` "\n"
>            `T.append` T.replicate 4 " "
>            `T.append` T.concat (map (T.justifyLeft 10 ' ' . T.show) deltaTs)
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

Recon is the reconciliation of sample header (independent of Instrument) and zone (direct dependent of Instrument).
It provides sufficient context for rendering.

> data Recon                               =
>   Recon {
>     _rPreZoneKey       :: PreZoneKey
>   , _rSampleMode       :: !A.SampleMode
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
> makeLenses ''Decayers
> makeLenses ''DevEnv
> makeLenses ''DevVertex
> makeLenses ''EnvBank
> makeLenses ''FixedDeltas
> makeLenses ''Recon
> makeLenses ''Segments
> makeLenses ''TimeFrame

The End