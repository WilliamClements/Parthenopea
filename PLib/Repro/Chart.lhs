> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE UnicodeSyntax #-}

Chart
William Clements
November 9, 2023

> module PLib.Repro.Chart (
>          chartColors
>        , chartEnvelope
>        , chartPoints
>        , graphSF
>        , Section( .. ) ) where
>
> import Control.Lens.Setter
> import Data.Default.Class
> import Data.Text ( Text )
> import qualified Data.Text               as T
> import qualified Data.Text.IO            as TIO
> import qualified Data.Vector.Unboxed     as VU
> import Diagrams.Prelude
> import Euterpea.IO.Audio.Types
> import Graphics.Rendering.Chart
> import Graphics.Rendering.Chart.Backend.Diagrams
> import PLib.Repro.Discrete
> import PLib.Repro.DiscreteWork
> import PLib.Repro.Envelopes
> import PLib.Repro.EnvelopesWork
> import PLib.Repro.Synthesizer
> import PLib.SoundFont.Utility

Chart =================================================================================================================

> data Section                             =
>   Section {
>     section_color    :: AlphaColour Double
>   , section_points   :: [(Double, Double)]}
>   deriving Show
>
> chartPoints            :: Text → Text → [Section] → IO Bool
> chartPoints title tag sects              =
>   do
>     let cars = plot_errbars_values .~ [symErrPoint x y dx dy | (x,y,dx,dy) ← vals']
>                    $ plot_errbars_title .~ "test"
>                    $ def
>     let plotVector = map (toPlot . stylize) sects
>     let layout' = layout_title .~ T.unpack title $ layout_plots .~ toPlot cars : plotVector $ def
>     let chart' = toRenderable layout'
>     let path = T.concat ["chaP", tag, ".svg"]
>     TIO.putStrLn $ T.unwords ["rendering", path]
>     _ ← renderableToFile def (T.unpack path) chart'
>     TIO.putStrLn $ T.unwords ["rendered", path]
>     return True
>   where
>     vals'                                = map padThem (concatMap section_points sects)
>                                              where padThem (x, y) = (x, y, 0, 0)
>
>     stylize            :: Section → Plot Double Double
>     stylize sect                         = 
>       let
>         noints = plot_points_style .~ filledCircles 2 sect.section_color
>                    $ plot_points_values .~ sect.section_points
>                    $ plot_points_title .~ "test data"
>                    $ def
>       in
>         toPlot noints
>
> chartColors            :: [AlphaColour Double]
>                                          =
>   cycle
>     [  blue    `withOpacity` 2
>     ,  orange  `withOpacity` 2
>     ,  green   `withOpacity` 2
>     ,  red     `withOpacity` 2
>     ,  purple  `withOpacity` 2]
>
> chartEnvelope          :: Text → TimeFrame → FEnvelope → Double → IO Bool
> chartEnvelope tag tf fe clockRate        = do
>   print segs
>   case mdsig of
>     Nothing                              → return False
>     Just dsig                            →
>       do
>         chartDiscreteSig clockRate nPoints dsig tag
>         return True
>   where
>     (r, segs)                            = proposeSegments tf fe
>     mdsig                                = vetAsDiscreteSig clockRate r segs
>     nPoints            :: Int            = round $ clockRate * (tf ^. tfSecsScored + 0.5)
> chartDiscreteSig       :: Double → Int → DiscreteSig Double → Text → IO Bool
> chartDiscreteSig clockRate nPoints dsig tag
>                                          = chartPoints "Discrete" tag [sec]
>   where
>     sec                                  = Section (opaque blue) (zip xs ys)
>     xs, ys             :: [Double]
>     xs                                   = map ((/ clockRate) . fromIntegral) [0::Int ..]
>     ys                                   = take nPoints (VU.toList dsig.dsigVec)
>
> graphSF                :: ∀ p . Clock p ⇒ Double → Double → Double → Signal p () Double → [(Double, Double)]
> graphSF secs clock startT sf
>   | abs (clock - sr) > epsilon           = error $ T.unpack $ T.unwords [fName, "(clock,sr)=", T.show (clock, sr)]
>   | nPoints >= 2 ^ (22::Int)             = error $ T.unpack $ T.unwords [fName, T.show nPoints, "is too large!"]
>   | nActual /= nPoints                   = error $ T.unpack $ T.unwords [fName, "(nPoints, nActual)=", T.show (nPoints, nActual)]
>   | otherwise                            = zip onsets (VU.toList vec)
>   where
>     fName              :: Text           = "graphSF"
>     sr                                   = rate (undefined::p)
>
>     nPoints            :: Int            = round (secs * clock)
>     vec                :: VU.Vector Double
>                                          = VU.take nPoints (deJust fName (fromSignal fName secs sf)).dsigVec
>     nActual            :: Int            = VU.length vec
>     onsets             :: [Double]       = [startT + (fromIntegral i/clock) | i ← [0..]]

The End