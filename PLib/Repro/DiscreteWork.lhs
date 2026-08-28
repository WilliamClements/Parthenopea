> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE ScopedTypeVariables #-}
> {-# LANGUAGE TemplateHaskell #-}
> {-# LANGUAGE UnicodeSyntax #-}

Discrete
William Clements
June 17, 2024

> module PLib.Repro.DiscreteWork where
>
> import Data.Complex
> import Data.Text ( Text )
> import qualified Data.Vector.Unboxed     as VU
> import Diagrams.Prelude hiding ( fc )
> import PLib.Repro.Modulation
> import PLib.SoundFont.Utility
>
> data FrequencyResponseStats              =
>   FrequencyResponseStats {
>       stRealExtent     :: (Double, Double)
>     , stImagExtent     :: (Double, Double)} deriving Show
> defFrequencyResponseStats
>                        :: FrequencyResponseStats
> defFrequencyResponseStats                =
>   FrequencyResponseStats (upsilon, -upsilon) (upsilon, -upsilon)
> data DiscreteSig a                       =
>   DiscreteSig {
>     dsigTag            :: Text
>     , dsigStats        :: DiscreteStats a
>     , dsigVec          :: VU.Vector a}
> instance ∀ a. (Show a, Coeff a, VU.Unbox a) ⇒ Show (DiscreteSig a) where
>   show                 :: DiscreteSig a → String
>   show dsig                              =
>     unwords [fName, show (dsig.dsigTag, dsig.dsigStats, measureFrequencyResponse dsig.dsigVec)]
>     where
>       fName                              = "DiscreteSig"
>
>       measureFrequencyResponse
>                        :: VU.Vector a → FrequencyResponseStats
>       measureFrequencyResponse           =
>         let
>           sfolder      :: FrequencyResponseStats → a → FrequencyResponseStats
>           sfolder fstats d               =
>             FrequencyResponseStats
>               (accommodate fstats.stRealExtent (realPart (acomplex d))) 
>               (accommodate fstats.stImagExtent (imagPart (acomplex d)))
>         in
>           VU.foldl' sfolder defFrequencyResponseStats
>
> data ResponseShape                       =
>     Block
>   | Bulge
>   | Decline
>     deriving (Eq, Show)
>
> data ResponseStrategy                    =
>     ResponseNormal
>   | ResponseAllPass
>     deriving (Eq, Show)
>
> data DiscreteStats a                     =
>   DiscreteStats {
>     _dsigLength        :: Int
>     , _stNumZeros      :: Int
>     , _stNZ16th        :: Int
>     , _stDCOffset      :: a
>     , _stVariance      :: a
>     , _stMaxAmp        :: Double} deriving Show
> defDiscreteStats       :: (Coeff a) ⇒ DiscreteStats a
> defDiscreteStats                         = DiscreteStats 0 0 0 azero azero 0
> makeLenses ''DiscreteStats

The End