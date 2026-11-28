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
> import PLib.Repro.Zone
> import PLib.Repro.ZoneWork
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
>     let vals'                            = map padThem (concatMap section_points sects)
>                                              where padThem (x, y) = (x, y, 0, 0)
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
> chartEnvelope          :: Text → DevEnv → Double → IO Bool
> chartEnvelope tag de clockRate           = -- WOX chartDevEnv (de ^. deSegments) tag
>   case mdsig of
>     Nothing                              → return False
>     Just dsig                            →
>       do
>         chartDiscreteSig clockRate nPoints dsig tag
>         return True
>   where
>     mdsig                                = envAsDiscreteSig clockRate de
>     nPoints            :: Int            = round $ clockRate * (de ^. deDropT + 0.1 {- WOX -})
>
> chartDevEnv       :: Segments → Text → IO Bool
> chartDevEnv (Segments amps deltaTs) tag
>                                          = chartPoints "DevEnv" tag [sec]
>   where
>     sec                                  = Section (opaque red) (zip ts amps)
>     ts                                   = snd $ foldl' addUp (0, []) deltaTs
>                                              where addUp sump d = (fst sump + d, snd sump ++ [fst sump + d])
> {-
>     addUp              :: (Double, [Double]) → Double → (Double, [Double])
>     addUp (total, soFar) d               = (total + d, soFar ++ [total + d])
> -}
>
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
>   | abs (clock - sr) > epsilon           = invokeError $ T.unwords [fName, "(clock,sr)=", T.show (clock, sr)]
>   | nPoints >= 2 ^ (22::Int)             = invokeError $ T.unwords [fName, T.show nPoints, "is too large!"]
>   | abs (nActual - nPoints) > 1          = invokeError $ T.unwords [fName, "(nPoints, nActual)=", T.show (nPoints, nActual)]
>   | otherwise                            = zip onsets (VU.toList vec)
>   where
>     fName              :: Text           = "graphSF"
>     sr                                   = rate (undefined::p)
>
>     nPoints            :: Int            = round (secs * sr)
>     vec                :: VU.Vector Double
>                                          = VU.take nPoints (deJust fName (fromSignal fName secs sf)).dsigVec
>     nActual            :: Int            = VU.length vec
>     onsets             :: [Double]       = [startT + (fromIntegral i/clock) | i ← [0..]]

The End