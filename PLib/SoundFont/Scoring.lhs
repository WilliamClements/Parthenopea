> {-# LANGUAGE NumericUnderscores  #-}
> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE ScopedTypeVariables #-}
> {-# LANGUAGE TupleSections #-}
> {-# LANGUAGE UnicodeSyntax #-}

Scoring
William Clements
September 12, 2024

> module PLib.SoundFont.Scoring
>        ( ArtifactGrade(..)
>        , badButMaybeFix
>        , combineMatches
>        , combinerd
>        , computeFFMatches
>        , defMatches
>        , Disposition(..)
>        , dropped
>        , establishWinners
>        , GMChoices(..)
>        , GMPlayable(..)
>        , hasImpact
>        , Impact(..)
>        , Matches(..)
>        , noClue
>        , PerGMScored(..)
>        , proposeCandidates
>        , ResultDispositions(..)
>        , Scan(..)
>        , scoreOnsets
>        , showWeights
>        , SFKeyType(..)
>        , SFScorable(..)
>        , showPerGM
>        , ssWeights
>        , virginrd
>        , wasRescued ) where
>
> import qualified Codec.SoundFont         as F
> import Data.Array.Unboxed
> import qualified Data.Audio              as A
> import qualified Data.Bifunctor          as BF
> import qualified Data.IntMap.Lazy        as LazyI
> import qualified Data.IntMap.Strict      as IntMap
> import Data.List
> import qualified Data.Map.Lazy           as Lazy
> import Data.Map.Strict ( Map )
> import qualified Data.Map.Strict         as Map
> import Data.Text (Text)
> import qualified Data.Text               as T
> import Data.Maybe
> import qualified Data.Vector.Strict      as VB
> import Euterpea.Music
> import PLib.Debug
> import PLib.Music.Siren
> import PLib.Music.SirenWork
> import PLib.Repro.Emission
> import PLib.Repro.Zone
> import PLib.SoundFont.Directives
> import PLib.SoundFont.SFSpec
> import PLib.SoundFont.Utility
> import qualified Text.FuzzyFind          as FF
  
notes on three kinds of scoring =======================================================================================

In order of when they occur in the overall process:

1. FuzzyFind        - For each *.sf2, we rank Sample and Instrument items whose names (strings) score highly when
                      fuzzy-matched versus keywords like "piano". Also that score poorly when fuzzy-matched versus
                      contra-keywords! The goal here is to pair a MIDI/GM instrument number with a good SoundFont
                      Instrument for rendering music.
                      
                      Percussion winners go mostly by matching incoming pitch with Zonal key range.
  
2. artifact grading - Before rendering, we bind the tournament winner (highest grade) to each GM InstrumentName or
                      NPInstrumentName. Empirically measured attributes (stereo, number of splits, fuzziness, etc.)
                      are weighted, summed, and compared.

3. zone scoring     - Nowadays  we just crunch all the pitch and velocity ranges so that incoming notes are
                      immediately mapped to suitable Zones.

This can be useful to do direct fuzzy experimentation in REPL

adhocFuzz              :: String → [String] → [Maybe FF.Alignment]
adhocFuzz inp                            = map (`FF.bestMatch` inp)

use "matching as" cache ===============================================================================================

> type AgainstKindResult                   = Double

> data PerGMScored                         =
>   PerGMScored {
>     pArtifactGrade     :: ArtifactGrade
>   , pKind              :: GMKind
>   , pAgainstKindResult :: AgainstKindResult
>   , pPerGMKey          :: PerGMKey
>   , szI                :: Text
>   , mszP               :: Maybe Text} deriving (Show)
> goodScore              :: PerGMScored → Bool
> goodScore score                          =
>   score.pAgainstKindResult > 0 && fromIntegral score.pArtifactGrade.pScore > stands
> showPerGM              :: PerGMScored → [Emission]
> showPerGM scored                         =
>   [emitShowL scored.pPerGMKey.pgkwFile 5] ++ [ToFieldL (T.unpack scored.szI) 22] ++ showmZ
>   where
>     showmZ                               = maybe [] showZ scored.mszP
>     showZ name                           = [Unblocked $ T.unpack name]
>
> class GMPlayable a where
>   toGMKind             :: a → GMKind
>   showGM               :: a → Text
>   select               :: ([InstrumentName], [NPInstrumentName]) → Bool → [a]
>   specialCase          :: a → Bool
>   getFuzzMap           :: FFMatches → Map a Fuzz
>
> instance GMPlayable InstrumentName where
>   toGMKind                               = Left
>   showGM                                 = T.show
>   select rost narrowInstrumentScope      =
>     if narrowInstrumentScope
>       then fst rost
>       else fst allKinds
>   specialCase kind                       = Percussion == kind
>   getFuzzMap                             = ffInst
>
> instance GMPlayable NPInstrumentName where
>   toGMKind                               = Right
>   showGM                                 = showNPI  
>   select rost narrowInstrumentScope      =
>     if narrowInstrumentScope
>       then snd rost
>       else snd allKinds
>   specialCase _                          = False
>   getFuzzMap                             = ffPerc
>
> class GMPlayable a ⇒ SFScorable a where
>   splitScore           :: a → [PreZone] → Double
>   fuzzFactor           :: a → Double
>
> instance SFScorable InstrumentName where
>   splitScore _ pzs                       = fromIntegral (length pzs)
>   fuzzFactor _                           = 7/8
>
> instance SFScorable NPInstrumentName where
>   splitScore _ _                         = 1
>   fuzzFactor _                           = 3/4
>
> data FFMatches =
>   FFMatches {
>     ffInput            :: !Text
>   , ffInst             :: Map InstrumentName Fuzz
>   , ffPerc             :: Map NPInstrumentName Fuzz} deriving Show
>
> data Matches                             =
>   Matches {
>     mSMatches          :: Lazy.Map PreSampleKey FFMatches
>   , mIMatches          :: Lazy.Map PerGMKey FFMatches}
> defMatches             :: Matches
> defMatches                               = Matches Lazy.empty Lazy.empty
> combineMatches         :: Matches → Matches → Matches
> combineMatches m1 m2                     =
>   m1{  mSMatches                         = Lazy.union m1.mSMatches    m2.mSMatches
>      , mIMatches                         = Lazy.union m1.mIMatches    m2.mIMatches}
>
> computeFFMatches       :: Rational → Text → Bool → FFMatches
> computeFFMatches conRatio inp narrow     = FFMatches 
>                                              inp
>                                              (combineFF ias ibs)
>                                              (combineFF pas pbs)
>   where
>     combineFF ffpros ffcons              =
>       Map.filter (>= 0) (Map.unionWith (+) ffpros (Map.map (* (- fromRational conRatio)) ffcons))
>
>     createFuzzMap getFFKeys              =
>       Map.fromList $ mapMaybe evalAgainstKindKeys (mapMaybe getFFKeys (select allKinds narrow))
>
>     evalAgainstKindKeys (kind, keys)     = if tot <= 0 then Nothing else Just (kind, tot)
>                                              where tot = evalAgainstKeys keys
>
>     evalAgainstKeys keys                 = sum $ zipWith evalAgainstOne keys weights
>       where
>         lFactor            :: Double     = sqrt $ fromIntegral $ length keys
>         weights            :: [Double]   = [1.9 / lFactor
>                                           , 1.6 / lFactor
>                                           , 1.25 / lFactor
>                                           , 1.17 / lFactor
>                                           , 1.14 / lFactor]
>
>     evalAgainstOne     :: Text → Double → Double
>     evalAgainstOne key weight            = maybe 0 ((* weight) . fromIntegral . FF.score) (FF.bestMatch (T.unpack key) (T.unpack inp))
>
>     ias = createFuzzMap instrumentProFFKeys
>     ibs = createFuzzMap instrumentConFFKeys
>
>     pas = createFuzzMap npiProFFKeys
>     pbs = createFuzzMap npiConFFKeys
> 
> data ArtifactGrade =
>   ArtifactGrade {
>     pScore             :: !Int
>   , pEmpiricals        :: [Double]}
>   deriving (Show)
>
> weighHints             :: Rational
> weighStereo            :: Rational
> weigh24Bit             :: Rational
> weighResolution        :: Rational
> weighConformance       :: Rational
> weighFuzziness         :: Rational
>
> ssWeights              :: [Double]
> ssWeights                                = [ fromRational weighHints
>                                            , fromRational weighStereo
>                                            , fromRational weigh24Bit
>                                            , fromRational weighResolution
>                                            , fromRational weighConformance
>                                            , fromRational weighFuzziness ]
> showWeights            :: Int → [Emission]
> showWeights spacing                      = concatMap (\weight → [emitShowL weight spacing]) ssWeights
>
> weighHints                               = 10
> weighStereo                              = 2
> weigh24Bit                               = 0
> weighResolution                          = 3/2
> weighConformance                         = 3
> weighFuzziness                           = 3
>
> zoneConforms           :: PreZone → Bool
> zoneConforms pz                          = not $ or unsupported
>   where
>     zone                                 = pz.pzSFZone
>     shdr                                 = effPZShdr pz
>
>     unsupported        :: [Bool]
>     unsupported                          =
>       [
>           case zone.zSampleMode of
>             Nothing                      → False
>             Just n                       → n == A.PressLoop
>         , case zone.zInitQ of
>             Nothing                      → False
>             Just n                       → n >= 480
>         , case zone.zScaleTuning of
>             Nothing                      → False
>             Just n                       → n /= 0 && n /= 100
>         , case zone.zExclusiveClass of
>             Nothing                      → False
>             Just n                       → n /= 0
>         , isJust zone.zVel
>         , isJust zone.zKey
>         , isJust zone.zKeyToModEnvHold
>         , isJust zone.zKeyToModEnvDecay
>         , shdr.end < shdr.start
>         , shdr.endLoop < shdr.startLoop
>       ]
>
> data GMChoices                           =
>   GMChoices {
>     gmFound          :: Bool
>   , gmPerGMKey       :: Maybe PerGMKey
>   , gmEmission       :: [Emission]}
>   deriving (Eq, Ord)

Scoring stuff =========================================================================================================

> noClue                 :: Text
> noClue                                   = ""
>
> deadset, rescueset     :: [Disposition]    -- a given list is filtered down to the three Dispositions
>                                            -- then we count "membership" per distinct Impact
>                                            -- ...dead if any counts are odd
> deadset                                  = [Violated, Dropped, Rescued]
>                                            -- the following only optionally appear in scan report
> rescueset                                = [Rescued]
>
> surveyDispositions     :: [Disposition] → [Scan] → Map Impact Int
> surveyDispositions dns                   = foldr survFold Map.empty
>   where
>     survFold           ::  Scan → Map Impact Int → Map Impact Int
>     survFold s m
>       | s.sDisposition `elem` dns        = Map.insertWith (+) s.sImpact 1 m
>       | otherwise                        = m
>
> dropped                :: [Scan] → Bool
> dropped ss                               =
>   surveyDispositions [Violated, Dropped] ss /= surveyDispositions [Rescued] ss
>
> hasImpact              :: Impact → [Scan] → Bool
> hasImpact impact                         = any (\s → s.sImpact == impact)
>
> wasRescued             :: Impact → [Scan] → Bool
> wasRescued impact                        = any (\s → s.sDisposition `elem` rescueset && s.sImpact == impact)
>
> badButMaybeFix         :: ∀ a. (Show a) ⇒ Bool → Impact → Text → a → a → [Scan]
> badButMaybeFix doFix imp fName bad good  =
>   if doFix
>     then [viol, resc]
>     else [viol]
>   where
>     viol                                 = Scan Violated imp fName (T.show bad)
>     resc                                 = Scan Rescued imp fName (T.show good)
>
> instance Show ResultDispositions where
>   show rd                                =
>     unwords [  "ResultDispositions"
>              , show (length rd.preSampleDispos, length rd.preInstDispos, length rd.preZoneDispos)]
>
> data SSHint =
>   DLow
>   | DMed
>   | DHigh
>   | DScore Double deriving Show
>
> scoreHint              :: SSHint → Rational
> scoreHint h                              = case h of
>                                              DLow            → -1
>                                              DMed            → 0
>                                              DHigh           → 1
>                                              DScore _        → 0 
>             
> foldHints              :: [SSHint] → Double
> foldHints                                = foldr ((+) . fromRational . scoreHint) 0
>
> -- hints
> data HintId =
>   HintId {
>     pNameF             :: String
>   , pNameI             :: String
>   , mpNameZ            :: Maybe String} deriving (Eq, Ord, Show)
>
> type HintBody          = String
>
> myHints                :: [(HintId, HintBody)]
> myHints                                  =
>   [
>       (HintId "editHiDef.sf2"             "Rock Tom"            (Just "TOM_S446.446T.L08")      , "analyze")
>     , (HintId "editHiDef.sf2"             "Tuba"                (Just "Tuba.A-A*B")             , "analyze")
>   ]
>                           
> qqHints                :: Map HintId HintBody
> qqHints                                  = Map.fromList myHints
>
> establishWinners       :: ([InstrumentName], [NPInstrumentName])
>                           → (Map InstrumentName [PerGMScored], Map NPInstrumentName [PerGMScored])
>                           → ResultDispositions
>                           → IO ((Map InstrumentName GMChoices, Map NPInstrumentName GMChoices), ResultDispositions)
> establishWinners rost m2 rd              = do
>   return ((cI, cP), rd'')
>   where
>     fName                                = "establishWinners"
>
>     (hI, hP)                             = BF.bimap (Map.map head)               (Map.map head)               m2
>     (cI, cP)                             = BF.bimap (foldl' (bump hI) Map.empty) (foldl' (bump hP) Map.empty) rost
>       where bump ref m kind              = Map.insert kind (kindChoices ref kind) m
>
>     rd'                                  = Map.foldlWithKey crown rd cI
>     rd''                                 = Map.foldlWithKey crown rd' cP
>
>     crown              :: ∀ k . (SFScorable k, Show k) ⇒ ResultDispositions → k → GMChoices → ResultDispositions
>     crown rdFold kind ch                 =
>       let
>         ssCrown                          = [Scan Modified Winner fName (T.show kind)] 
>         doOne pergm                      = dispose pergm{pgkwBag = Nothing} ssCrown rdFold
>       in maybe rdFold doOne ch.gmPerGMKey
>         
>     kindChoices m k
>       | isJust pergm                     =
>           GMChoices
>             True
>             pergm
>             (trueChoice k (deJust "kindChoices" mscored))
>       | specialCase k                    =
>           GMChoices
>             True
>             pergm
>             [Blanks 3, ToFieldL (T.unpack $ showGM k) 22, Unblocked "(pseudo-instrument)", EndOfLine]
>       | otherwise                        =
>           GMChoices
>             False
>             Nothing
>             (falseChoice k)
>       where
>         mscored                          = Map.lookup k m
>         pergm                            = mscored >>= (Just . pPerGMKey)
>
>         trueChoice kind scored           =
>           [Blanks 3, ToFieldL (T.unpack $ showGM kind) 22, Unblocked " ... "] ++ showPerGM scored ++ [EndOfLine]
>         falseChoice kind                 =
>           [Blanks 3, ToFieldL (T.unpack $ showGM kind) 22, Unblocked " not found", EndOfLine]

tournament starts here ================================================================================================

> proposeCandidates      :: Directives
>                           → ([InstrumentName], [NPInstrumentName]) 
>                           → VB.Vector (LazyI PreZone)
>                           → Map PerGMKey PerInstrument
>                           → Matches
>                           → IO (Map InstrumentName [PerGMScored], Map NPInstrumentName [PerGMScored])
> proposeCandidates dives rost vpzdbs perIs matches
>                                          = do
>   return $ Map.foldlWithKey propose (Map.empty, Map.empty) perIs
>   where
>     fName                                = "proposeCandidates"
>
>     narrow                               = dives.narrowRosterForBoot
>     competes                             = dives.multipleCompetes
>
>     propose (wI, wP) pergmI perI         = (proposeInst, proposePerc)
>       where
>         pzdb           :: LazyI PreZone
>         pzdb                             = vpzdbs VB.! pergmI.pgkwFile
>
>         proposeInst    :: Map InstrumentName [PerGMScored]
>         proposeInst                      =
>           let
>             iMatches = deJust "iMatches" (Lazy.lookup pergmI matches.mIMatches)
>           in
>             proposeXAs iMatches wI pergmI
>            
>         proposePerc    :: Map NPInstrumentName [PerGMScored]
>         proposePerc                      = IntMap.foldl' propose wP pergmsP
>           where
>             pergmsP                      = IntMap.fromSet cv (ownedOnly perI)
>                                              where cv bix = pergmI {pgkwBag = (Just . fromIntegral) bix}
>             propose wpFold pergmP
>               | isNothing mkind          = wpFold
>               | isNothing mffm           = wpFold
>               | otherwise                = proposeXAs ffm wpFold pergmP
>               where
>                 mz     :: Maybe PreZone  = pergmP.pgkwBag >>= Just . (pzdb LazyI.!) . fromIntegral
>                 mkind  :: Maybe NPInstrumentName
>                                          = mz >>= getAP >>= pitchToNPI
>                 mffm   :: Maybe FFMatches
>                                          =
>                   mz >>= (zdSampleIndex . pzDigest)
>                      >>= Just . PreSampleKey pergmI.pgkwFile
>                      >>= (`Lazy.lookup` matches.mSMatches)
>                 ffm                      = deJust "mffm" mffm
>
>     getAP  :: PreZone → Maybe AbsPitch
>     getAP pz                             = pz.pzDigest.zdKeyRange >>= pickAbsPitch 
>       where
>         pickAbsPitch   :: (Word, Word) → Maybe AbsPitch
>         pickAbsPitch (lo, hi)            =
>           let
>             intersected                  = BF.bimap (max lo) (min hi) npiPitchRangeW
>           in
>             if uncurry (>) intersected
>               then Nothing
>               else (Just . fromIntegral . fst) intersected
>
>     proposeXAs         :: ∀ a. (Ord a, SFScorable a, Show a) ⇒
>                           FFMatches
>                           → Map a [PerGMScored]
>                           → PerGMKey
>                           → Map a [PerGMScored]
>     proposeXAs iMatches wX pergmX    = foldl' (xaEnterTournament iMatches pergmX []) wX i2Fuzz'
>       where
>         i2Fuzz                       = Map.filterWithKey isInRoster (getFuzzMap iMatches)
>                                          where isInRoster k _ = k `elem` select rost narrow
>         i2Fuzz'                      =
>           if competes
>             then Map.keys i2Fuzz
>             else (singleton . fst) (Map.findMax i2Fuzz)
>
>     xaEnterTournament  :: ∀ a. (Ord a, SFScorable a, Show a) ⇒
>                           FFMatches
>                           → PerGMKey
>                           → [SSHint]
>                           → Map a [PerGMScored]
>                           → a
>                           → Map a [PerGMScored]
>     xaEnterTournament ffm pergm hints wins kind
>       | goodScore scored                 = Map.insertWith (++) kind [scored] wins
>       | otherwise                        = wins
>       where
>         pzdb                             = vpzdbs VB.! pergm.pgkwFile
>         perI                             = perIs Map.! pergm{pgkwBag = Nothing}
>         iName                            = perI.piChanges.cnName
>
>         scope          :: LazyI PreZone  =             {- [BagIndex → pz]                        -}
>           let
>             oneZone bix                  = LazyI.singleton bix (pzdb LazyI.! bix)
>             zones                        = accessPreZones "scope" pzdb (ownedOnly perI)
>           in
>             maybe zones (oneZone . fromIntegral) pergm.pgkwBag
>
>         mnameZ         :: Maybe Text     = pergm.pgkwBag
>                                            >>= Just . (pzdb LazyI.!) . fromIntegral
>                                            >>= \q → Just (T.pack $ F.sampleName (effPZShdr q))
>
>         computeGrade   :: LazyI PreZone → ArtifactGrade
>         computeGrade pzs                 = gradeEmpiricals (Grader ssWeights 500) empiricals
>           where
>             zs                           = LazyI.elems pzs
>             empiricals :: [Double]       = [   foldHints hints
>                                              , fromRational $ scoreBool $ isStereoInst zs
>                                              , fromRational $ scoreBool $ is24BitInst zs
>                                              , computeResolution zs
>                                              , fromRational $ scoreBool $ all zoneConforms zs
>                                              , fuzz]
>             howgood                      = akResult - stands
>             fuzz       :: Double
>               | howgood > 0.000_001      = max 0 (logBase 2 howgood) * fuzzFactor kind
>               | otherwise                = 0
>   
>         scored         :: PerGMScored    =
>           PerGMScored 
>             (computeGrade scope)
>             (toGMKind kind) 
>             akResult 
>             pergm 
>             iName 
>             mnameZ
>
>         computeResolution
>                        :: [PreZone] → Double
>         computeResolution pzs
>           | null pzs                     = invokeError $ T.unwords [fName, "null pzs"]
>           | otherwise                    = m1 * evalSplits kind + m2 * evalSampleSize
>           where
>             theSplit                     = splitScore kind pzs
>             evalSplits _
>               | theSplit <= 1            = 1
>               | otherwise                = log (m3 * theSplit)
>             evalSampleSize               = sum (map durScoring pzs) / fromIntegral (length pzs)
>
>             m1, m2, m3 :: Double
>             m1                           = 2/3
>             m2                           = 1/3
>             m3                           = 3 * if isStereoInst pzs then 1/2 else 1
>
>         durScoring     :: PreZone → Double
>         durScoring pz                    = if score < 0.01 then -10 else 1
>           where
>             shdr                         = effPZShdr pz
>             zd                           = pz.pzDigest
>             score                        = sampleSize / fromIntegral shdr.sampleRate
>
>             sampleSize :: Double
>             sampleSize                   = fromIntegral $ xEnd - xStart
>               where
>                 xStart :: Word           = shdr.start + fromIntegral zd.zdStart
>                 xEnd   :: Word           = shdr.end + fromIntegral zd.zdEnd
>
>         akResult                         = fromMaybe 0 (Map.lookup kind (getFuzzMap ffm))
>
> data Disposition                         =
>   Accepted | Modified | Violated | Rescued | Dropped | NoChange
>   deriving (Eq, Ord, Show)
>
> data Impact                              =
>   ToProgram | ToCache | Winner
>      | NoZones | BadZones
>      | BadName
>      | BadSampleRate | BadSampleType | BadSampleLimits
>      | BadAppliedLimits | BadStereoPartner | RomBased | BadGMRange 
>      | Paired | Orphaned
>      | Absorbing | Absorbed | NoAbsorption    
>      | Unrecognized | Narrow | NoPercZones
>      | Captured | Adopted | SwitchedToMono | AdoptedAsMono | GlobalZone
>   deriving (Eq, Ord, Show)
>
> virginrd               :: ResultDispositions
> virginrd                                 = ResultDispositions 
>                                              Lazy.empty 
>                                              Lazy.empty 
>                                              Lazy.empty
>
> data Scan                                =
>   Scan {
>     sDisposition       :: !Disposition
>   , sImpact            :: !Impact
>   , sFunction          :: !Text
>   , sClue              :: !Text}
>   deriving (Eq, Show)
>
> data ResultDispositions                  =
>   ResultDispositions {
>     preSampleDispos    :: Lazy.Map PreSampleKey     [Scan]
>   , preInstDispos      :: Lazy.Map PerGMKey         [Scan]
>   , preZoneDispos      :: Lazy.Map PreZoneKey       [Scan]}
> combinerd rd1 rd2                        =
>   rd1{  preSampleDispos                  = Lazy.unionWith (++) rd1.preSampleDispos rd2.preSampleDispos
>       , preInstDispos                    = Lazy.unionWith (++) rd1.preInstDispos   rd2.preInstDispos
>       , preZoneDispos                    = Lazy.unionWith (++) rd1.preZoneDispos   rd2.preZoneDispos}

>
> class SFKeyType a where
>   sfkey                :: Int → Word → a
>   wfile                :: a → Int
>   wblob                :: a → Word
>   kname                :: a → FileArrays → [Emission]
>   inspect              :: a → ResultDispositions → [Scan]
>   dispose              :: a → [Scan] → ResultDispositions → ResultDispositions
>
> instance SFKeyType PreSampleKey where
>   sfkey                                  = PreSampleKey
>   wfile k                                = k.pskwFile
>   wblob k                                = k.pskwSampleIndex
>   kname k farr                           = [Unblocked (show (ssShdrs farr ! wblob k).sampleName)]
>   inspect presk rd                       = fromMaybe [] (Lazy.lookup presk rd.preSampleDispos)
>   dispose presk ss rd                    =
>     rd{preSampleDispos = Lazy.insertWith (flip (++)) presk ss rd.preSampleDispos}
>
> instance SFKeyType PerGMKey where
>   sfkey wF wI                            = stdPerGMKey wF (fromIntegral wI)
>   wfile k                                = k.pgkwFile
>   wblob k                                = k.pgkwInst
>   kname k farr                           = [Unblocked (show (ssInsts farr ! wblob k).instName)]
>   inspect pergm rd                       = fromMaybe [] (Lazy.lookup pergm rd.preInstDispos)
>   dispose pergm ss rd                    =
>     rd{preInstDispos = Lazy.insertWith (flip (++)) pergm ss rd.preInstDispos}
>
> instance SFKeyType PreZoneKey where
>   sfkey _ _                              = invokeError "sfkey not supported for PreZoneKey"
>   wfile k                                = k.pzkwFile
>   wblob k                                = k.pzkwInst
>   kname k farr                           =    kname (stdPerGMKey k.pzkwFile (fromIntegral k.pzkwInst)) farr
>                                            ++ [comma]
>                                            ++ kname (PreSampleKey k.pzkwFile k.pzkwSampleIndex) farr
>   inspect prezk rd                       = fromMaybe [] (Lazy.lookup prezk rd.preZoneDispos)
>   dispose prezk ss rd                    =
>     rd{preZoneDispos = Lazy.insertWith (flip (++)) prezk ss rd.preZoneDispos}

Utilities =============================================================================================================

> isPossible, stands, isConfirmed
>                        :: Double
> isPossible                               = 50
> stands                                   = 100
> isConfirmed                              = 200
>
> isPossible', stands', isConfirmed'
>                        :: Double → Bool
> isPossible' fuzz                         = fuzz > isPossible
> stands' fuzz                             = fuzz > stands
> isConfirmed' fuzz                        = fuzz > isConfirmed
>
> scoreOnsets  :: Int → [Double] → Array Int Int
> scoreOnsets nBins ts
>   | traceAlways trace_SO False           = undefined
>   | otherwise                            = hist (0, nBins - 1) is
>   where
>      safemax, safemin :: [Double] → Double
>      safemax ts0
>        | null ts0                        = 0
>        | otherwise                       = maximum ts0
>      safemin ts0
>        | null ts0                        = 0
>        | otherwise                       = minimum ts0
>   
>      hi, lo, fact      :: Double
>      hi                                  = safemax ts + 0.000_000_1
>      lo                                  = safemin ts - 0.000_000_1
>      fact                                = fromIntegral nBins / (hi - lo)
>
>      is                :: [Int]
>      is                                  = map enfloor ts
>                                              where enfloor t = floor ((t - lo) * fact)
>
>      trace_SO =
>        T.unwords [ "scoreOnsets lo, hi, fact="
>                , T.show (safemin ts)
>                , ":", T.show (safemax ts)
>                , ":", T.show fact
>                , "ts="
>                , T.show (length ts)
>                , "is="
>                , T.show (length is)]
>
> hist                   :: (Ix a, Integral b) ⇒ (a,a) → [a] → Array a b
> hist bnds is                             = accumArray (+) 0 bnds [(i, 1) | i ← is, inRange bnds i]
>
> data Grader =
>   Grader {
>     gorWeights         :: [Double]
>   , gorScalar          :: Double} 
> gradeEmpiricals        :: Grader → [Double] → ArtifactGrade
> gradeEmpiricals grader emps              = ArtifactGrade (consume (grader.gorScalar * lincombo)) emps
>   where
>     fName                                = "gradeEmpiricals"
>
>     wSize                                = length grader.gorWeights
>     eSize                                = length emps
>     lincombo           :: Double         =
>       profess
>         (wSize == eSize)
>         (T.unwords [fName, "wSize =", T.show wSize, "eSize =", T.show eSize])
>         (sum $ zipWith (*) emps grader.gorWeights)
>     consume            :: Double → Int
>     consume x                            =
>       profess
>         (x == clip (-1_000_000, 1_000_000) x)
>         (T.unwords [fName, "fatal scoring out of bounds numbers like", T.show x])
>         (round x)
>
> instrumentConFFKeys    :: InstrumentName → Maybe (InstrumentName, [Text])
> instrumentConFFKeys inst                 = embed inst keys
>   where
>    keys = case inst of
>       AcousticBass              → Just            ["drum", "brass", "bassoon", "tremolo", "elec"]
>       AcousticGrandPiano        → Just            ["drum", "harp", "upright", "bright", "mellow", "elec"]
>       AcousticGuitarNylon       → Just            ["drum", "bass"]
>       AcousticGuitarSteel       → Just            ["drum", "bass"]
>       Agogo                     → Just            ["hi", "low"]
>       BrightAcousticPiano       → Just            ["elec", "grand"]
>       Cello                     → Just            ["tremolo", "strike", "pluck", "stacc"]
>       Contrabass                → Just $ singleton "tremolo"
>       ElectricBassFingered      → Just            ["drum", "bassoon", "acous", "brass"]
>       ElectricBassPicked        → Just            ["drum", "bassoon", "acous", "brass"]
>       ElectricGuitarJazz        → Just            ["drum", "bass"]
>       EnglishHorn               → Just $ singleton "french"
>       Flute                     → Just $ singleton "pan"
>       FrenchHorn                → Just $ singleton "english"
>       FretlessBass              → Just            ["brass", "bassoon"]
>       GuitarFretNoise           → Just            ["clean", "nylon"]
>       HammondOrgan              → Just            ["church", "rock", "rotary"]
>       HonkyTonkPiano            → Just            ["grand", "rhodes"]
>       OrchestralHarp            → Just            ["harpsi"]
>       OrchestraHit              → Just $ singleton "kit"
>       OverdrivenGuitar          → Just $ singleton "rever"
>       RhodesPiano               → Just            ["upright", "grand"]
>       SlapBass1                 → Just            ["brass", "bassoon", "synth"]
>       SlapBass2                 → Just            ["brass", "bassoon", "synth"]
>       SynthBass1                → Just            ["brass", "bassoon", "slap"]
>       SynthBass2                → Just            ["brass", "bassoon", "slap"]
>       SynthDrum                 → Just            ["bass"]
>       TelephoneRing             → Just $ singleton "string"
>       Trombone                  → Just            ["elec", "tom"]
>       Trumpet                   → Just $ singleton "mute"
>       Violin                    → Just            ["tremolo", "strike", "pluck", "stacc"]
>       _                         → Nothing
>
> instrumentProFFKeys    :: InstrumentName → Maybe (InstrumentName, [Text])
> instrumentProFFKeys inst                 = embed inst keys
>   where
>     keys = case inst of
>       AcousticGrandPiano        → Just            ["piano", "grand", "concert"]
>       BrightAcousticPiano       → Just            ["piano", "bright", "brite"]
>       ElectricGrandPiano        → Just            ["piano", "elec"]
>       HonkyTonkPiano            → Just            ["honky", "tonk", "piano"]
>       RhodesPiano               → Just            ["rhodes", "piano"]
>       ChorusedPiano             → Just            ["chorused", "piano"]
>       Harpsichord               → Just            ["harpsi", "harpsichord"]
>       Clavinet                  → Just $ singleton "clav"
>       Celesta                   → Just $ singleton "celesta"
>       Glockenspiel              → Just $ singleton "glockenspiel"
>       MusicBox                  → Just $ singleton "musicbox"
>       Vibraphone                → Just            ["vibra", "phone"]
>       Marimba                   → Just $ singleton "marimba"
>       Xylophone                 → Just $ singleton "xylo"
>       TubularBells              → Just            ["tubular", "bells"]
>       Dulcimer                  → Just $ singleton "dulcimer"
>       HammondOrgan              → Just            ["organ", "hamm"]
>       PercussiveOrgan           → Just            ["organ", "percuss"]
>       RockOrgan                 → Just            ["organ", "rock"] 
>       ChurchOrgan               → Just            ["organ", "church"]
>       ReedOrgan                 → Just            ["organ", "reed", "accord"]
>       Accordion                 → Just $ singleton "accord"
>       Harmonica                 → Just $ singleton "harmonica"
>       TangoAccordion            → Just            ["accordion", "tango"]
>       AcousticGuitarNylon       → Just            ["nylon", "guit", "acous"]
>       AcousticGuitarSteel       → Just            ["steel", "guit", "acous"]
>       ElectricGuitarJazz        → Just            ["jazz", "guit", "elec"]
>       ElectricGuitarClean       → Just            ["clean", "guit", "elec"]
>       ElectricGuitarMuted       → Just            ["mute", "guit", "elec"]
>       OverdrivenGuitar          → Just            ["over", "driv", "guit"]
>       DistortionGuitar          → Just            ["dist", "guit", "fuzz"]
>       GuitarHarmonics           → Just            ["harmonics", "guit"]
>       AcousticBass              → Just            ["bass", "acous"]
>       ElectricBassFingered      → Just            ["bass", "finger", "elec"]
>       ElectricBassPicked        → Just            ["bass", "pick", "elec"]
>       FretlessBass              → Just            ["fret", "less", "bass"] 
>       SlapBass1                 → Just            ["bass", "slap", "1"]
>       SlapBass2                 → Just            ["bass", "slap", "2"]
>       SynthBass1                → Just            ["bass", "synth", "1"]
>       SynthBass2                → Just            ["bass", "synth", "2"]
>       Violin                    → Just $ singleton "violin"
>       Viola                     → Just $ singleton "viola"
>       Cello                     → Just $ singleton "cello"
>       Contrabass                → Just $ singleton "contrabass"
>       TremoloStrings            → Just            ["tremolo", "string"]
>       PizzicatoStrings          → Just            ["string", "pizzicato"]
>       OrchestralHarp            → Just            ["harp", "orch", "concert"]
>       Timpani                   → Just            ["timpani", "timp"]
>       StringEnsemble1           → Just            ["ensemble", "string", "1"]
>       StringEnsemble2           → Just            ["ensemble", "string", "2"]
>       SynthStrings1             → Just            ["synth", "string", "1"]
>       SynthStrings2             → Just            ["synth", "string", "2"]
>       ChoirAahs                 → Just            ["choir", "aahs", "chorus"]
>       VoiceOohs                 → Just            ["voice", "oohs", "chorus"]
>       SynthVoice                → Just            ["voice", "synth"]
>       OrchestraHit              → Just            ["orch", "hit"]
>       Trumpet                   → Just            ["trumpet", "trump"]
>       Trombone                  → Just $ singleton "trom"
>       Tuba                      → Just $ singleton "tuba"
>       MutedTrumpet              → Just            ["trumpet", "mute"]
>       FrenchHorn                → Just            ["horn", "french"]
>       BrassSection              → Just            ["brass", "section"]
>       SynthBrass1               → Just            ["brass", "synth", "1"]
>       SynthBrass2               → Just            ["brass", "synth", "2"]
>       SopranoSax                → Just            ["sax" , "sopr"]
>       AltoSax                   → Just            ["sax" , "alto"]
>       TenorSax                  → Just            ["sax" , "tenor"]
>       BaritoneSax               → Just            ["sax" , "bari"]
>       Oboe                      → Just $ singleton "oboe"
>       Bassoon                   → Just $ singleton "bassoon"
>       EnglishHorn               → Just            ["horn", "english"]
>       Clarinet                  → Just $ singleton "clarinet"
>       Piccolo                   → Just $ singleton "piccolo"
>       Flute                     → Just $ singleton "flute"
>       Recorder                  → Just $ singleton "recorder"
>       PanFlute                  → Just $ singleton "panflute"
>       BlownBottle               → Just            ["bottle", "blown"]
>       Shakuhachi                → Just $ singleton "shakuhachi"
>       Whistle                   → Just $ singleton "whistle"
>       Ocarina                   → Just $ singleton "ocarina"
>       Lead1Square               → Just $ singleton "lead1square"
>       Lead2Sawtooth             → Just $ singleton "lead2sawtooth"
>       Lead3Calliope             → Just $ singleton "calliop"
>       Lead4Chiff                → Just $ singleton "lead4chiff"
>       Lead5Charang              → Just $ singleton "lead5charang"
>       Lead6Voice                → Just $ singleton "lead6voice"
>       Lead7Fifths               → Just $ singleton "lead7fifths"
>       Lead8BassLead             → Just $ singleton "lead8basslead"
>       Pad1NewAge                → Just             ["new", "age"]
>       Pad2Warm                  → Just             ["pad", "warm"]
>       Pad3Polysynth             → Just $ singleton "pad3polysynth"
>       Pad4Choir                 → Just             ["pad", "choir"]
>       Pad5Bowed                 → Just $ singleton "pad5bowed"
>       Pad6Metallic              → Just $ singleton "pad6metallic"
>       Pad7Halo                  → Just             ["halo", "pad"]
>       Pad8Sweep                 → Just             ["sweep", "pad"]
>       FX1Train                  → Just $ singleton "train"
>       FX2Soundtrack             → Just $ singleton "soundtrack"
>       FX3Crystal                → Just $ singleton "crystal"
>       FX4Atmosphere             → Just $ singleton "atmosphere"
>       FX5Brightness             → Just $ singleton "brightness"
>       FX6Goblins                → Just $ singleton "goblins"
>       FX7Echoes                 → Just $ singleton "echoes"
>       FX8SciFi                  → Just $ singleton "scifi"
>       Sitar                     → Just $ singleton "sitar"
>       Banjo                     → Just $ singleton "banjo"
>       Shamisen                  → Just $ singleton "shamisen"
>       Koto                      → Just $ singleton "koto"
>       Kalimba                   → Just $ singleton "kalimba"
>       Bagpipe                   → Just $ singleton "bagpipe"
>       Fiddle                    → Just $ singleton "fiddle"
>       Shanai                    → Just $ singleton "shanai"
>       TinkleBell                → Just            ["bell", "tinkle"]
>       Agogo                     → Just $ singleton "agogo"
>       SteelDrums                → Just            ["drums", "steel"]
>       Woodblock                 → Just $ singleton "woodblock"
>       TaikoDrum                 → Just            ["drum", "taiko"]
>       MelodicDrum               → Just            ["drum", "melodic"]
>       SynthDrum                 → Just            ["drum", "synth"]
>       ReverseCymbal             → Just            ["cymbal", "reverse"]
>       GuitarFretNoise           → Just            ["fret", "noise", "guit"]
>       BreathNoise               → Just            ["breath", "noise"]
>       Seashore                  → Just $ singleton "seashore"
>       BirdTweet                 → Just            ["bird", "tweet"]
>       TelephoneRing             → Just            ["tele", "ring"]
>       Helicopter                → Just $ singleton "helicopter"
>       Applause                  → Just $ singleton "applause"
>       Gunshot                   → Just $ singleton "gunshot"
>       _                         → Nothing
>
> npiConFFKeys           :: NPInstrumentName → Maybe (NPInstrumentName, [Text])
> npiConFFKeys npi                         = embed npi keys
>   where
>     keys
>       | npi == clip percPitchRange npi   = pkeys
>       | otherwise                        = nkeys
>
>     nkeys                                = Nothing
>     pkeys                                = case forcePitchToPerc npi of
>       AcousticBassDrum          → Just            ["elec"]
>       AcousticSnare             → Just            ["elec"]
>       BassDrum1                 → Just            ["orch", "concert"]
>       ClosedHiHat               → Just            ["door"]
>       _                         → Nothing
>
> npiProFFKeys           :: NPInstrumentName → Maybe (NPInstrumentName, [Text])
> npiProFFKeys npi                         = embed npi keys
>   where
>     keys
>       | npi == clip percPitchRange npi   = pkeys
>       | otherwise                        = nkeys
>
>     nkeys
>       | npi < 21                         = Nothing
>       | npi < 35                         =
>         case npi of
>           21                             → Just            ["tap", "brush", "tap1"]
>           22                             → Just            ["tap", "brush", "tap2"]
>           23                             → Just            ["tap", "brush", "tap3"]
>           24                             → Just            ["tap", "brush", "tap4"]
>           25                             → Just            ["tap", "brush", "tap5"]
>           26                             → Just            ["tap", "brush", "tap6"]
>           27                             → Just            ["highq"]
>           28                             → Just            ["whip", "slap"]
>           29                             → Just            ["scratch", "push"]
>           30                             → Just            ["scratch", "pull"]
>           31                             → Just            ["stick", "click"]
>           32                             → Just            ["chirp", "click"]
>           33                             → Just            ["metro", "click"]
>           34                             → Just            ["metro", "bell"]
>           _                              → Nothing
>       | npi < 82                         = Nothing
>       | npi < 109                        =
>         case npi of
>           82                             → Just            ["shaker"]
>           83                             → Just            ["bell", "sleigh", "jingle"]
>           84                             → Just            ["tree", "bell"]
>           85                             → Just            ["casta"]
>           86                             → Just            ["surdo", "mute", "stroke", "dead"]
>           87                             → Just            ["surdo", "open"]
>           _                              → Just            ["custom", "effect"]
>       | otherwise                        = Nothing
>
>     pkeys                                = case forcePitchToPerc npi of
>       AcousticBassDrum          → Just            ["drum", "acous", "bass", "concert"]
>       BassDrum1                 → Just            ["kick", "drum", "bass"]
>       SideStick                 → Just            ["side", "stick"]
>       AcousticSnare             → Just            ["snare", "drum", "acous"]
>       HandClap                  → Just            ["clap", "hand"]
>       ElectricSnare             → Just            ["snare", "elec", "drum"]
>       LowFloorTom               → Just            ["tom", "floor", "low"]
>       ClosedHiHat               → Just            ["hihat", "close"]
>       HighFloorTom              → Just            ["tom", "high", "floor"]
>       PedalHiHat                → Just            ["hihat", "pedal"]
>       LowTom                    → Just            ["tom", "low"]
>       OpenHiHat                 → Just            ["hihat", "open"]
>       LowMidTom                 → Just            ["tom", "mid", "low"]
>       HiMidTom                  → Just            ["tom", "high", "mid"]
>       CrashCymbal1              → Just            ["crash", "cymbal", "1"]
>       HighTom                   → Just            ["tom", "high"]
>       RideCymbal1               → Just            ["cymbal", "ride", "1"]
>       ChineseCymbal             → Just            ["cymbal", "chinese"]
>       RideBell                  → Just            ["bell", "ride"]
>       Tambourine                → Just            ["tambo"]
>       SplashCymbal              → Just            ["cymbal", "splash"]
>       Cowbell                   → Just            ["cowbell"]
>       CrashCymbal2              → Just            ["crash", "cymbal", "2"]
>       Vibraslap                 → Just            ["vibraslap"]
>       RideCymbal2               → Just            ["cymbal", "ride", "2"]
>       HiBongo                   → Just            ["bongo", "hi"]
>       LowBongo                  → Just            ["bongo", "low"]
>       MuteHiConga               → Just            ["conga", "mute", "hi"]
>       OpenHiConga               → Just            ["conga", "open", "hi"]
>       LowConga                  → Just            ["conga", "low"]
>       HighTimbale               → Just            ["timbale", "hi"]
>       LowTimbale                → Just            ["timbale", "low"]
>       HighAgogo                 → Just            ["agogo", "hi"]
>       LowAgogo                  → Just            ["agogo", "low"]
>       Cabasa                    → Just            ["cabasa"]
>       Maracas                   → Just            ["maracas"]
>       ShortWhistle              → Just            ["whistle", "short"]
>       LongWhistle               → Just            ["whistle", "long"]
>       ShortGuiro                → Just            ["guiro", "short"]
>       LongGuiro                 → Just            ["guiro", "long"]
>       Claves                    → Just            ["claves"]
>       HiWoodBlock               → Just            ["woodblock", "hi"]
>       LowWoodBlock              → Just            ["woodblock", "low"]
>       MuteCuica                 → Just            ["cuica", "mute"]
>       OpenCuica                 → Just            ["cuica", "open"]
>       MuteTriangle              → Just            ["triangle", "mute"]
>       OpenTriangle              → Just            ["triangle", "open"]
>
> embed                  :: a → Maybe b → Maybe (a, b)
> embed kind                               = fmap (kind,)
>
> scoreBool              :: Bool → Rational
> scoreBool x = if x then 1 else (-1)

The End