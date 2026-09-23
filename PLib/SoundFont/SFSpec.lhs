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
> interRemark               :: Text → Int → Text → TabSection
> interRemark tName nLen tTime             = runSteps "interRemark"
>   [  Row Clear
>    , Under legendRemark "name" tName
>    , Under legendRemark "length" (T.show nLen)
>    , Under legendRemark "deltaTime" tTime]
>
> writeFileByTabSections    :: Directives → Text → VB.Vector (Either TabSection TabGroup) → IO ()
> writeFileByTabSections dives path items = do
>   mapM_ blastItem items
>   where
>     blastItem eor                        = do
>       either blastTab blastGroup eor
>       TIO.appendFile (T.unpack path) "\n" 
>
>     blastTab tab                         = do
>       let buffer                         = renderTab tab
>       TIO.appendFile (T.unpack path) buffer
>       remarkProgress tab (T.length buffer)
>
>     blastGroup tg                        = do
>       let tabs                           = VB.fromList (tg ^. tgTabs)
>       nLen                               ← CM.foldM blastGroupTab 0 tabs
>       CM.unless (VB.null tabs) (remarkProgress (VB.last tabs) nLen)
>
>     blastGroupTab heldOver tab           = do
>       let buffer                         = renderTab tab
>       TIO.appendFile (T.unpack path) buffer 
>       let thisLen                        = T.length buffer
>       let lengthToGo                     = heldOver + thisLen
>       return lengthToGo
>
>     remarkProgress tab nLen              = do
>        utcNow                            ← getCurrentTime
>        let inter                         = interRemark (tab ^. tiName) nLen (formatDeltaTime utcNow dives.inception)
>        TIO.putStr $ renderTab inter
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
>   writeFileByTabSections dives path (prolog VB.++ items VB.++ epilog)
>
>   let tab                                = runSteps "wrote"
>         [  Row Clear
>          , Unblocked $ T.unwords ["wrote", path]]
>   TIO.putStr $ renderTab tab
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