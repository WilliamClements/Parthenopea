> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE UnicodeSyntax #-}

ShowResults
William Clements
May 28, 2026

> module Eng.ShowResults (
>         showResults ) where
>
> import Control.Lens hiding ( element )
> import Control.Monad                     as CM
> import qualified Data.Bifunctor          as BF
> import Data.IntMap.Strict ( IntMap )
> import qualified Data.IntMap.Strict      as IntMap
> import Data.List
> import Data.Map.Strict ( Map )
> import qualified Data.Map.Strict         as Map
> import Data.Maybe
> import Data.Ord
> import qualified Data.Text               as T
> import Data.Text ( Text )
> import qualified Data.Text.IO            as TIO
> import qualified Data.Vector.Strict      as VB
> import Eng.GenSpec
  
Modifiers to filter ouput =============================================================================================

> showLevel              :: GenSumLevel
> showLevel                                = GSRollLevel
>
> skipRaw                :: Bool
> skipRaw                                  = False

Start with the overall rollup and recurse down ========================================================================

> showResults            :: GenSum → IO ()
> showResults rootGenSum                   = do
>   TIO.putStrLn $ T.unwords ["num Files", T.show nFiles]
>   TIO.putStrLn $ T.unwords ["num Insts", T.show nInsts]
>   TIO.putStrLn $ T.unwords ["num Zones", T.show nZones]
>   showGenSum rootGenSum
>   where
>     nFiles, nInsts, nZones
>                        :: Int
>     (nFiles, nInsts, nZones)             = overallCounts rootGenSum
>
> showGenSum             :: GenSum → IO ()
> showGenSum gensum                        = do
>   outputHeader
>   outputLeaders
>   outputStats
>   outputEnv
>   outputSlate
>   recurseOutput
>   where
>     outputHeader, outputStats, outputEnv, outputSlate, recurseOutput, outputLeaders
>                        :: IO ()
>     outputHeader                         = do
>       TIO.putStrLn ""
>       TIO.putStrLn $ T.unwords [T.show (gensum ^. gsLevel), gensum ^. gsTag]
>     outputLeaders                        = do
>       TIO.putStrLn $ T.unwords ["\nGenerators by popularity:", T.show (gensum ^. gsZoneCount), "zones"]
>       let genDatas                       = VB.toList $ VB.filter (not . isEmpty) (gensum ^. gsGenSlate)
>       let leaders      :: [GenData]      = sortOn (Down . evalEach) genDatas
>                                              where evalEach gd = gd ^. gOccur
>       CM.mapM_ printLeader leaders
>       where
>         printLeader    :: GenData → IO ()
>         printLeader gd                   =
>           let
>             gen        :: GenEnum        = gd ^. gGen
>             gix                          = fromEnum gen
>             sout       :: Text           = T.unwords [  T.justifyLeft 3 ' ' (T.show gix)
>                                                          , T.justifyLeft 32 ' ' (T.show gen)
>                                                          , sPercent]
>             sPercent   :: Text           = percent (gd ^. gOccur) (gensum ^. gsZoneCount)
>           in
>             TIO.putStrLn sout
>     outputStats                          = do
>       TIO.putStrLn $ T.unwords ["\nGenerator statistics:"]
>       CM.mapM_ statsOneGen allGens
>       TIO.putStrLn $ T.unwords ["\n\n"]
>     outputEnv                            = do
>       TIO.putStrLn $ T.unwords ["\nModulation Envelope configs (total=", T.show (total (gensum ^. gsModEnvMap)), "):\n"]
>       showEnvMap (gensum ^. gsModEnvMap) (gensum ^. gsZoneCount)
>       TIO.putStrLn $ T.unwords ["\nVolume Envelope configs (total=", T.show (total (gensum ^. gsVolEnvMap)), "):\n"]
>       showEnvMap (gensum ^. gsVolEnvMap) (gensum ^. gsZoneCount)
>       TIO.putStrLn "\n"
>       where
>         total          :: Map EConfig Int → Int
>         total                            = sum . Map.elems
>     outputSlate                          = do
>       CM.unless skipRaw
>         (do
>            let genDatas                  = VB.filter (not . isEmpty) (gensum ^. gsGenSlate)
>            CM.mapM_ print genDatas)

Conditionally propagate showGenSum to subservients ====================================================================

>     recurseOutput                        = do
>       CM.unless
>         (fromEnum showLevel >= fromEnum (gensum ^. gsLevel))
>         (CM.mapM_ showGenSum (gensum ^. gsSubSums))

Collate (modulation or volume) envelope configurations by occurrence ==================================================

>     showEnvMap         :: Map EConfig Int → Int → IO ()
>     showEnvMap envMap zcount             = do
>       CM.unless (Map.null envMap) (CM.mapM_ (uncurry showEConfig) arrivals)
>       where
>         arrivals       :: [(Int, EConfig)]    
>         arrivals                         = sortBy (comparing Down) (Map.foldrWithKey shuffle [] envMap)
>                                               where shuffle ec count acc = (count, ec) : acc
>         showEConfig    :: Int → EConfig → IO ()
>         showEConfig count ec             = TIO.putStrLn $ T.unwords [percent count zcount, T.show ec]

Compute and show numerical statistics for each value-bearing generator type ===========================================

>     statsOneGen genOne                   = statsOneGenData ((gensum ^. gsGenSlate) VB.! fromEnum genOne)
>     statsOneGenData genData              = do
>       CM.unless noData (TIO.putStrLn $ T.unlines stats)
>       where
>         gen            :: GenEnum        = genData ^. gGen
>         gix                              = fromEnum gen
>         spec                             = specVector VB.! gix
>
>         noData, noDefault, noClip, noUnits
>                        :: Bool
>         noData                           = isEmpty genData
>         noDefault                        = isNothing (spec ^. gDefault)
>         noClip                           = isNothing (spec ^. gClip)
>         noUnits                          = (spec ^. gUnit) == NoUnit
>
>         safeDefault    :: Int            = fromMaybe 0 (spec ^. gDefault)
>         safeClip       :: (Int, Int)     = fromMaybe (0, 0) (spec ^. gClip)
>
>         strUnit        :: Text
>         mcv            :: Maybe (Double → Double)
>         (strUnit, mcv)                   = unitAction (spec ^. gUnit)
>
>         m              :: IntMap Int     = genData ^. gHisto
>         n              :: Int            = (gensum ^. gsZoneCount) - (genData ^. gOccur) 
>         defaults       :: IntMap Int     = IntMap.fromList [(safeDefault, n)]
>
>         pMean, pStdDev, sMean, sStdDev, uMean, uStdDev, vMean, vStdDev
>                        :: Double
>         (pMean, pStdDev)                 = dispersion (IntMap.unionWith (+) m defaults) Nothing
>         (sMean, sStdDev)                 = dispersion m                                 Nothing
>         (uMean, uStdDev)                 = dispersion (IntMap.unionWith (+) m defaults) mcv
>         (vMean, vStdDev)                 = dispersion m                                 mcv
>
>         stats          :: [Text]
>         stats                            =
>           let
>             tHead      :: Text           = T.unwords [  T.justifyLeft 3 ' ' (T.show gix)
>                                                          , T.justifyLeft 32 ' ' (T.show gen)
>                                                          , T.show spec]
>             tOccur     :: Text           = T.justifyRight 68 ' ' (T.unwords ["Occurence:", sPercent])
>             sPercent                     = percent (genData ^. gOccur) (gensum ^. gsZoneCount)
>             genResult                    = InUnits
>                                              strUnit
>                                              (BF.bimap (converti mcv) (converti mcv) safeClip)
>                                              (converti mcv safeDefault)
>             tResult    :: [Text]         = [T.replicate 37 (T.singleton ' ')
>                                             `T.append`
>                                              T.show genResult | not (noDefault || noClip)]
>             t1, t2, u1, u2, tt, uu
>                        :: [Text]
>             t1                           = [showDispersion noDefault    False True  (pMean, pStdDev)]
>             t2                           = [showDispersion noData       False False (sMean, sStdDev)]
>             u1                           = [showDispersion noDefault    True True   (uMean, uStdDev)]
>             u2                           = [showDispersion noData       True False  (vMean, vStdDev)]
>
>             tt                           = t1 ++ t2
>             uu                           = if isNothing mcv then [] else u1 ++ u2
>           in
>             if noUnits
>               then [tHead, tOccur]
>               else [tHead, tOccur] ++ tt ++ tResult ++ uu
>
> showDispersion         :: Bool → Bool → Bool → (Double, Double) → Text
> showDispersion noDispersion isUnit isPop (mean, stdDev)
>                                          =
>   if noDispersion
>     then showNa
>     else showDis
>   where
>     tLabel                               = T.justifyLeft 16 ' ' makeLabel
>     showNa                               = T.unwords [tLabel, T.justifyRight 32 ' ' "n/a"]
>     showDis                              = T.unwords [tLabel, showMean, "+-", showStdDev]
>       where
>         showMean                         = T.justifyRight 24 ' ' (T.show mean)
>         showStdDev                       = T.justifyLeft  24 ' ' (T.show stdDev)
>
>     makeLabel                            = T.replicate 5 (T.singleton ' ')
>                                              `T.append`
>                                              (if isPop then "pop." else "sample.")
>                                              `T.append`
>                                              (if isUnit then "unit" else "raw")
>
> dispersion             :: IntMap Int → Maybe (Double → Double) → (Double, Double)
> dispersion m mcv
>   | null m                               = error "dispersion: absence of vals would cause divide-by-zero"
>   | round denom == (1::Int)              = (accum, 0)
>   | otherwise                            = (mean, stdDev)
>   where
>     mean                                 = accum / denom
>     stdDev                               = sqrt (accumSquares / (denom - 1))
>
>     denom, mean, stdDev, accum, accumSquares
>                        :: Double
>     (denom, accum, accumSquares)         =
>       let
>         grow (dF, aF, sF) i v            = (dF + vF, aF + vF * iF, sF + vF * deltaF * deltaF)
>           where
>             iF                           = converti mcv i
>             vF                           = fromIntegral v
>             deltaF                       = mean - iF
>       in
>         IntMap.foldlWithKey grow (0, 0, 0) m
>
> testDis                :: [Int] → (Double, Double)
> testDis is                               = dispersion histo Nothing
>   where
>     histo                                = foldl' groove IntMap.empty is
>                                              where groove m i = IntMap.insertWith (+) i 1 m
>
> overallCounts          :: GenSum → (Int, Int, Int)
> overallCounts gensum                     = foldl' shredCounts (0, 0, 0) (flatten gensum)
>   where
>     flatten leaf                         = leaf : concatMap flatten (VB.toList (leaf ^. gsSubSums))
>     shredCounts (x, y, z) eachGenSum     =
>       case eachGenSum ^. gsLevel of
>         GSFileLevel    → (x + 1,     y,     z)
>         GSInstLevel    → (x,     y + 1,     z)
>         GSZoneLevel    → (x,         y,     z + 1)
>         _              → (x,         y,     z)
>
> percent                :: Int → Int → Text
> percent n denom                          =
>   let
>     frac               :: Double         = fromIntegral n / fromIntegral denom
>     nPercent           :: Int            = round (frac * 100)
>     tPercent           :: Text           = T.justifyRight 8 ' ' (T.show nPercent `T.append` "%")
>     tOccur             :: Text           = T.justifyRight 12 ' ' ("(" `T.append` T.show n `T.append` ")")
>   in
>     tPercent `T.append` tOccur

The End