> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE UnicodeSyntax #-}

SFSpec
William Clements
April 16, 2023

> module PLib.SoundFont.SFSpec where
>
> import qualified Codec.SoundFont         as F
> import Control.Lens
> import qualified Control.Monad           as CM
> import Data.Array.Unboxed
> import qualified Data.Audio              as A
> import Data.Char
> import Data.Int ( Int8, Int16 )
> import Data.IntSet (IntSet)
> import qualified Data.IntSet             as IntSet
> import Data.Text ( Text )
> import qualified Data.Text               as T
> import qualified Data.Text.IO            as TIO
> import Data.Time
> import qualified Data.Vector.Strict      as VB
> import Euterpea.IO.MIDI.GeneralMidi ( )
> import PLib.Repro.Smashing
> import PLib.SoundFont.Directives
> import PLib.SoundFont.TabSection
> import PLib.SoundFont.Utility
  
implementing SoundFont spec ===========================================================================================

> type SampleIndex                         = Word
> type InstIndex                           = Int
> type BagIndex                            = Word
> type Fuzz                                = Double
>
> data SampleType                          =
>   SampleTypeMono
>   | SampleTypeRight
>   | SampleTypeLeft
>   | SampleTypeLinked
>   | SampleTypeOggVorbis
>   | SampleTypeRomMono
>   | SampleTypeRomRight
>   | SampleTypeRomLeft
>   | SampleTypeRomLinked
>   deriving (Eq, Show)
>
> toSampleType           :: Word → SampleType
> toSampleType hex                         = deJust "toMaybeSampleType" (toMaybeSampleType hex)
>
> toMaybeSampleType      :: Word → Maybe SampleType
> toMaybeSampleType n                      =
>   case n of
>     0x0                                  → Just SampleTypeMono
>     0x1                                  → Just SampleTypeMono
>     0x2                                  → Just SampleTypeRight
>     0x4                                  → Just SampleTypeLeft
>     0x8                                  → Just SampleTypeLinked
>     0x10                                 → Just SampleTypeOggVorbis
>     0x8001                               → Just SampleTypeRomMono
>     0x8002                               → Just SampleTypeRomRight
>     0x8004                               → Just SampleTypeRomLeft
>     0x8008                               → Just SampleTypeRomLinked
>     _                                    → Nothing
>
> fromSampleType             :: SampleType → Word
> fromSampleType stype =
>   case stype of
>     SampleTypeMono                       → 0x1
>     SampleTypeRight                      → 0x2
>     SampleTypeLeft                       → 0x4
>     SampleTypeLinked                     → 0x8
>     SampleTypeOggVorbis                  → 0x10
>     SampleTypeRomMono                    → 0x8001
>     SampleTypeRomRight                   → 0x8002
>     SampleTypeRomLeft                    → 0x8004
>     SampleTypeRomLinked                  → 0x8008
>
> data PerGMKey                            =
>   PerGMKey {
>     pgkwFile           :: !Int
>   , pgkwInst           :: !Word
>   , pgkwBag            :: !(Maybe Word)}
>   deriving (Eq, Ord, Show)
> stdPerGMKey            :: Int → Int → PerGMKey
> stdPerGMKey wFile wInst                  =
>   PerGMKey
>     wFile
>     (fromIntegral wInst)
>     Nothing
>
> data ChangeNameItem                      = FixBadName deriving Eq
>
> data ChangeName a                        =
>   ChangeName {
>     cnSource           :: a
>   , cnChanges          :: [ChangeNameItem]
>   , cnName             :: Text}
>
> data PreSampleKey                        =
>   PreSampleKey {
>     pskwFile           :: !Int
>   , pskwSampleIndex    :: !Word}
>   deriving (Eq, Ord, Show)
> type PreSample                           = ChangeName F.Shdr
>
>
> data PreZoneKey                          =
>   PreZoneKey {
>     pzkwFile           :: !Int
>   , pzkwInst           :: !Word
>   , pzkwBag            :: !Word
>   , pzkwSampleIndex    :: !Word}
>   deriving (Eq, Ord, Show)
>
> data FileArrays                          = 
>   FileArrays {
>     ssInsts            :: Array Word F.Inst
>   , ssIBags            :: Array Word F.Bag
>   , ssIGens            :: Array Word F.Generator
>   , ssIMods            :: Array Word F.Mod
>   , ssShdrs            :: Array Word F.Shdr}
>
> effPSShdr              :: PreSample → F.Shdr
> effPSShdr ps                             = ps.cnSource{F.sampleName = T.unpack ps.cnName}
> isLeftPS               :: PreSample → Bool
> isLeftPS ps                              = Just SampleTypeLeft == toMaybeSampleType (effPSShdr ps).sampleType
> isRightPS              :: PreSample → Bool
> isRightPS ps                             = Just SampleTypeRight == toMaybeSampleType (effPSShdr ps).sampleType
>
> data PerInstrument                       =
>   PerInstrument {
>     piChanges          :: ChangeName F.Inst
>   , pOwned             :: IntSet
>   , pCrossing          :: IntSet
>   , pSmashing          :: Smashing Word}
> allBixen, ownedOnly    :: PerInstrument → IntSet
> allBixen perI                            = perI.pOwned `IntSet.union` perI.pCrossing
> ownedOnly perI                           = perI.pOwned
> instance Show PerInstrument where
>   show perI                              = unwords ["PerInstrument", show (perI.pOwned, perI.pCrossing)]
>
> data SampleArrays                        = 
>   SampleArrays {
>     ssData             :: A.SampleData Int16
>   , ssM24              :: Maybe (A.SampleData Int8)}

remark = something written to standard output in a structured way =====================================================

> specTimeStamp          :: Directives → Text → IO ()
> specTimeStamp dives msg                  =
>   do
>     utcNow                               ← getCurrentTime
>     TIO.putStrLn $ T.unwords [msg, "Delta:", formatDiffUTCTime utcNow dives.inception]
>
> openingRemarks         :: ZonedTime → TabSection
> openingRemarks tNow                      = runSteps "openingRemarks"
>   [  Row Clear
>    , Unblocked $ T.show tNow
>    , Row Clear] 
>
> closingRemarks         :: ZonedTime → ZonedTime → TabSection
> closingRemarks tLater tEarlier           = runSteps "closingRemarks"
>   [  Row Clear
>    , Unblocked "Elapsed: "
>    , Unblocked (formatDiffZonedTime tLater tEarlier)
>    , Row Clear
>    , Row Clear
>    , Unblocked "The End" ]
>
> legendRemark              :: TabSection
> legendRemark                             = runSteps "legendRemark"
>   [  Row Clear
>    , Blanks 3
>    , CaptionL 20 "name"
>    , Blanks 3
>    , CaptionL 12 "length"
>    , Blanks 3
>    , CaptionL 15 "deltaTime"]
>
> interTabRemark               :: Text → Int → TabSection
> interTabRemark tName nLen                   = runSteps "tab"
>   [  Row Clear
>    , Under legendRemark "name" tName
>    , Under legendRemark "length" (T.show nLen)]
>
> interWriteRemark               :: Text → Int → Text → TabSection
> interWriteRemark tName nLen tTime             = runSteps "interRemark"
>   [  Row Clear
>    , Under legendRemark "name" tName
>    , Under legendRemark "length" (T.show nLen)
>    , Under legendRemark "deltaTime" tTime]
>
> writeFileByTabSections    :: Directives → Text → VB.Vector (Either TabSection TabGroup) → IO ()
> writeFileByTabSections dives path eors   = do
>   lastLot                                ← VB.foldM blastItem (0, T.empty) eors
>   forceFlush lastLot
>   return ()
>   where
>     blastItem bufferIn eor               = do
>       bufferOut                          ← either blastTab blastGroup eor
>       emit "\n" bufferOut
>       where 
>         blastTab tab                     = do
>           let buffer                     = renderTab tab
>           tabProgress (tab ^. tiName) (T.length buffer)
>           emit buffer bufferIn
>         blastGroup tg                    = do
>           let buffer                     = renderTabGroup tg
>           tabProgress (tg ^. tgName) (T.length buffer)
>           emit buffer bufferIn
>         emit new (count, old)            = do
>           flush (count + T.length new, old `T.append` new)      
>
>     flush (count, buffer)                = do
>       if count >= dives.lotSize
>         then forceFlush (count, buffer)
>         else return (count, buffer)
>     forceFlush (count, buffer)           = do
>       CM.when (count > 0)
>               (do
>                  TIO.appendFile (T.unpack path) buffer
>                  writeProgress "flush" count)
>       return (0, T.empty)
>
>     tabProgress tName nLen               = do
>        let inter                         = interTabRemark tName nLen
>        TIO.putStr $ renderTab inter
>     writeProgress tName nLen             = do
>       utcNow                             ← getCurrentTime
>       let inter                          = interWriteRemark tName nLen (formatDiffUTCTime utcNow dives.inception)
>       TIO.putStr $ renderTab inter
>           
> writeReportByTabSections  :: Directives → Text → ZonedTime → VB.Vector (Either TabSection TabGroup) → IO ()
> writeReportByTabSections dives path tsStarted items
>                                          = do
>   let prolog_                            = runSteps "prolog"
>         [  Row Clear
>          , Unblocked (T.show tsStarted)]
>   let epilog_                            = runSteps "epilog"
>         [  Row Clear
>          , Unblocked (T.show dives)
>          , Row Clear
>          , Row Clear
>          , Unblocked "The End"]
>
>   let prolog                             = VB.singleton (Left prolog_)
>   let epilog                             = VB.singleton (Left epilog_)
>
>   TIO.putStrLn $ T.unwords ["writing", path]
>   writeFileByTabSections dives path (prolog VB.++ items VB.++ epilog)
>   TIO.putStrLn $ T.unwords ["wrote", path]
>
> goodChar               :: Char → Bool
> goodChar cN                              = isAscii cN && not (isControl cN)
>
> goodName               :: String → Bool
> goodName name                            = not (null name) && all goodChar name
>
> fixName                :: String → String
> fixName name
>   | null name                            = "<noname>"
>   | otherwise                            = map (\cN → if goodChar cN then cN else '_') name

Returning rarely-changed hard-coded report names ======================================================================

> reportPassageName, reportRangesName, reportScanName, reportTournamentName
>                        :: Text
> reportPassageName                        = "Passage.report"
> reportRangesName                         = "Ranges.report"
> reportScanName                           = "Scan.report"
> reportTournamentName                     = "Tournament.report"

The End