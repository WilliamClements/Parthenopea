> {-# LANGUAGE Arrows #-}
> {-# LANGUAGE NumericUnderscores #-}
> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE ScopedTypeVariables #-}
> {-# LANGUAGE TemplateHaskell #-}
> {-# LANGUAGE UnicodeSyntax #-}

Discrete
William Clements
June 17, 2024

> module Parthenopea.Repro.DiscreteWork where
>
> import qualified Codec.Wav               as W
> import Control.Arrow.Operations
> import Control.Lens hiding ( element )
> import Data.Array.Unboxed
> import qualified Data.Audio              as A
> import qualified Data.Bifunctor          as BF
> import Data.Complex
> import Data.Int ( Int32 )
> import Data.MemoTrie ( memo )
> import qualified Data.Vector.Unboxed     as VU
> import Diagrams.Prelude hiding ( fc )
> import Euterpea.IO.Audio.Basics ( outA )
> import Euterpea.IO.Audio.Types ( AudioSample(..), Clock(..), Signal )
> import Numeric.FFT ( fft, ifft )
> import Parthenopea.Music.Siren
> import Parthenopea.Repro.Modulation
> import Parthenopea.SoundFont.Utility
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