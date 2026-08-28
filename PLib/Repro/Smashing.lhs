> {-# LANGUAGE NumericUnderscores #-}
> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE ScopedTypeVariables #-}
> {-# LANGUAGE UnicodeSyntax #-}

Smashing
William Clements
February 10, 2025

> module PLib.Repro.Smashing (
>          allCellsEqualTo
>        , getLeafCells
>        , lookupCell
>        , Smashing(..)
>        , smashSmashings
>        , SmashStats(..)
>        , smashSubspaces ) where
>
> import Data.IntMap.Strict (IntMap)
> import qualified Data.IntMap.Strict      as IntMap
> import Data.Ix
> import Data.Maybe
> import Data.Text ( Text )
> import qualified Data.Text               as T
> import qualified Data.Vector.Unboxed     as VU
> import PLib.Debug
> import PLib.SoundFont.Utility

Ranged lookup =========================================================================================================

"Write once, read many" characterizes a cache. A "smashing" summarizes all winners of a game for quick lookup.

When you have an Instrument, a NoteOn, and the LR of target channel, the "game" pinpoints which Zone to use to play
the note. The smashing for this purpose is 128 x 128 x 2 covering all possible NoteOns, and Left/Right. We use
a flat vector for the cache and custom-index it by the three coordinates. (See computeInstSmashup.)

The winning Zone(s) drive the note synthesis. We get the "subspaces" (range specifications) up front which we
"smash" together to populate the flat vector.

This source file implements a _generalization_ of above definition (going to arguably comical lengths to support (and
test!) spaces with more than three dimensions). 

> data Smashing i                          =
>   Smashing {
>     smashTag           :: !Text
>     , smashDims        :: ![i]
>     , smashSpaces      :: IntMap [(i, i)]
>     , smashStats       :: SmashStats
>     , smashVec         :: VU.Vector (i, i)}
> instance ∀ i . Show i ⇒ Show (Smashing i) where
>   show Smashing{smashTag, smashStats}    = unwords ["Smashing", show (smashTag, smashStats)]
> data SmashStats                          =
>   SmashStats {
>     countNothings      :: Int
>   , countSingles       :: Int
>   , countMultiples     :: Int}
>   deriving (Eq, Show)
>
> developSmashStats      :: ∀ i. (Ix i, Num i, Show i, VU.Unbox i) ⇒ VU.Vector (i,i) → SmashStats
> developSmashStats                        = VU.foldl' sfolder (SmashStats 0 0 0)
>   where
>     sfolder            :: SmashStats → (i, i) → SmashStats
>     sfolder stats (_, count)
>       | count == 0                       = stats{countNothings  = stats.countNothings + 1}
>       | count == 1                       = stats{countSingles   = stats.countSingles + 1}
>       | otherwise                        = stats{countMultiples = stats.countMultiples + 1}

Each space (of nspaces) contains exactly ndims (3 in the Midi case) ranges. If dim is the value of a dimension then
the associated range is implicitly 0..dim-1

Say you have ndims=2 dimensions each of 64 extent. (Partially) covering overall 64x64 space are nspaces=3 "zones". 

Zone 1: 32..57 "pitch", 11..47 "velocity"
Zone 2: 21..40        , 20..21
Zone 3: 0..1          , 0..1

You see there is some overlap between Zone 1 and Zone 2.

> smashSubspaces         :: ∀ i . (Integral i, Ix i, Show i, VU.Unbox i) ⇒
>                           Text → [i] → IntMap [Maybe (i, i)] → Smashing i
> smashSubspaces tag dims spaces_
>   | traceIf trace_SSS False              = undefined
>   | otherwise                            =
>   Smashing 
>     tag 
>     dims
>     spaces
>     (developSmashStats svector)
>     svector
>   where
>     fName                :: Text         = "smashSubspaces"
>     trace_SSS            :: Text         = T.unwords [fName, tag, T.show spaces_]
>
>     spaces              :: IntMap [(i, i)]
>                                          = IntMap.map (zipWith expand dims) spaces_
>                                              where expand dim = fromMaybe (0, dim-1)
>     mag                :: Int            = fromIntegral $ product dims
>     svector                              = IntMap.foldlWithKey blendIn (VU.replicate mag (0, 0)) spaces
>
>     blendIn            :: VU.Vector (i, i) → Int → [(i, i)] → VU.Vector (i, i)
>     blendIn vec spaceId_ rngs
>       | traceNot trace_EA False          = undefined
>       | otherwise                        = VU.accum smashCell vec eAssocs
>       where
>         fName          :: Text           = "blendIn"
>         trace_EA       :: Text           = T.unwords [fName, T.show (spaceId, rngs)]
>
>         spaceId        :: i              = fromIntegral spaceId_
>         coords         :: [[i]]          = traverse walkRange rngs
>                                              where walkRange (x, y) = [x..y]
>         eAssocs        :: [(Int, (i, i))]
>                                          =
>           profess
>             (0 <= mag && mag <= 32_768 && all (uncurry validRange) (zip dims rngs))
>             (T.unpack $ T.unwords [fName, "range violation", tag, T.show mag, T.show dims, T.show spaces])
>             (map ((, (spaceId, 1)) . computeCellIndex dims) coords)

Smashing smashings ====================================================================================================

We smash smashings together in the Midi case when we merge multiple Instruments into one. The function smashCell acts
as a zipper to carry out the you-know-what (smashing, stupid!)

> smashSmashings         :: ∀ i . (Ix i, Num i, Show i, VU.Unbox i) ⇒ Smashing i → Smashing i → Smashing i
> smashSmashings s1 s2
>   | traceIf trace_SS False               = undefined
>   | otherwise                            =
>   Smashing
>     fName
>     dims
>     (s1.smashSpaces `IntMap.union` s2.smashSpaces)
>     (developSmashStats svector)
>     svector
>   where
>     fName                                = "smashSmashings"
>     trace_SS                             = T.unwords [fName, T.show s1, T.show s2]
>
>     svector                              = VU.zipWith smashCell s1.smashVec s2.smashVec
>
>     dims                                 =
>       profess
>         (s1.smashDims == s2.smashDims)
>         (T.unpack $ T.unwords [fName, "dims mismatch?!?"])
>         s1.smashDims
>
> {-# INLINE smashCell #-}
> smashCell              :: ∀ i . (Ix i, Num i) ⇒ (i, i) → (i, i) → (i, i)
> smashCell (spaceId1, cnt1) (spaceId2, cnt2)
>   | cnt2 == 0                            = (spaceId1, cnt1)
>   | otherwise                            = (spaceId2, cnt1 + cnt2)
>
> validRange             :: ∀ i . (Ix i, Num i) ⇒ i → (i, i) → Bool
> validRange dim (r, s)                    = 0 <= dim && r <= s && inZRange r dim && inZRange s dim
>
> validCoords            :: ∀ i . (Ix i, Num i, VU.Unbox i) ⇒ [i] → Smashing i → Bool
> validCoords coords s                     = and $ zipWith inZRange coords s.smashDims

Navigation ============================================================================================================

> getLeafCells           :: ∀ i . (Integral i, Ix i, Num i, Show i, VU.Unbox i) ⇒ [i] → Smashing i → VU.Vector (i, i)
> getLeafCells coords s
>   | not (validCoords coords s)           = error $ unwords [fName, "invalid coords"]
>   | otherwise                            = VU.slice cellix leafDim s.smashVec
>   where
>     fName                                = "getLeafCells"
>
>     leafDim, cellix    :: Int
>     leafDim                              = (fromIntegral . last) s.smashDims
>     cellix                               = computeCellIndex s.smashDims (init coords ++ [0])
>
> lookupCell             :: ∀ i . (Integral i, Ix i, Num i, Show i, VU.Unbox i) ⇒ [i] → Smashing i → (i, i)
> lookupCell coords s
>   | not (validCoords coords s)           = error $ unwords [fName, "invalid coords"]
>   | null measured                        = error $ unwords [fName, "smashup has no subspaces"]
>   | snd cell > 0                         = cell
>   | otherwise                            = (snd $ minimum measured, 1)
>   where
>     fName                                = "lookupCell"
>
>     cell               :: (i, i)         = s.smashVec VU.! computeCellIndex s.smashDims coords
>     measured           :: IntMap (Double, i)
>     measured                             = IntMap.mapWithKey measure s.smashSpaces
>       where
>         measure spaceId space            =
>           minimum (map (distance (fromIntegral spaceId) coords) (listOutPoints space))
>
>         distance bix [] []                   = (0, bix)
>         distance bix (x:xs) (y:ys)           = (var + fst (distance bix xs ys), bix)
>           where
>             delta, var :: Double
>             delta                            = fromIntegral (x - y)
>             var                              = delta * delta
>         distance _ _ _                       = error $ unwords ["distance:", "args have unequal lengths"]
>
> listOutPoints          :: ∀ i . (Integral i) ⇒ [(i, i)] → [[i]]
> listOutPoints []                         = [[]]
> listOutPoints ((r, s) : ranges)          =
>   let
>     listOut                              = listOutPoints ranges
>   in
>     map ([r] ++) listOut ++ map ([s] ++) listOut
>
> computeCellIndex       :: ∀ i . (Integral i) ⇒ [i] → [i] → Int
> computeCellIndex [] []                   = 0
> computeCellIndex (_:dims) (rng:rngs)     = fromIntegral (rng * product dims) + computeCellIndex dims rngs
> computeCellIndex _ _                     = error $ unwords [fName, "input dims and coords have unequal lengths"]
>   where
>     fName                                = "computeCellIndex"
>
> allCellsEqualTo        :: ∀ i . (Integral i, VU.Unbox i) ⇒ Smashing i → Maybe (i, i)
> allCellsEqualTo smashup                  =
>   let
>     cand               :: (i, i)         = smashup.smashVec VU.! 0
>     allix              :: [Int]          = [0..(VU.length smashup.smashVec - 1)]
>     match j                              = cand == (smashup.smashVec VU.! j)
>   in
>     if all match allix
>       then Just cand
>       else Nothing

The End