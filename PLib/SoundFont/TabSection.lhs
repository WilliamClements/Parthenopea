> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE TemplateHaskell #-}
> {-# LANGUAGE UnicodeSyntax #-}

TabSection
William Clements
September 3, 2026

> module PLib.SoundFont.TabSection where
>
> import Control.Lens
> import Data.Map.Strict (Map)
> import qualified Data.Map.Strict         as Map
> import Data.Maybe
> import Data.Text ( Text )
> import qualified Data.Text               as T
> import qualified Data.Vector.Strict      as VB
> import PLib.SoundFont.Utility
  
Provide tabular output services =======================================================================================

Types -----------------------------------------------------------------------------------------------------------------

> data Justification where
>    JustLeft :: Justification
>    JustRight :: Justification
>    JustCenter :: Justification
>    deriving (Enum, Eq, Ord, Show)
>
> data TabCellStyle                        =
>   TabCellStyle {
>     _cellWidth         :: Int
>   , _cellJust          :: Justification}
>   deriving (Eq, Ord, Show)
> defTabCellStyle                          = TabCellStyle 0 JustLeft
>
> data TabCell                             =
>   TabCell {
>     _cellStyle         :: TabCellStyle
>   , _cellText          :: Text
>   , _cellStart         :: Int}
>   deriving (Eq, Ord, Show)
> defTabCell                               = TabCell defTabCellStyle T.empty 0
>
> data TabRow where
>   TabRow               :: {
>     _rowTag            :: Text
>   , _rowCells          :: VB.Vector TabCell} → TabRow
>   deriving (Eq, Ord, Show)
>
> data TabSection                          =
>   TabSection {
>     _tiRows            :: VB.Vector TabRow
>   , _tiCellMap         :: Map Text (Int, Int)
>   , _tiCursor          :: Int}
>   deriving (Eq, Ord, Show)
> defTab                                   = TabSection VB.empty Map.empty 0

> data TabStep where
>   AddCaptionC          :: Int → Text → TabStep
>   AddCaptionL          :: Int → Text → TabStep
>   AddCaptionR          :: Int → Text → TabStep
>   AddItemC             :: Int → Text → TabStep
>   AddItemL             :: Int → Text → TabStep
>   AddItemR             :: Int → Text → TabStep
>   Blanks               :: Int → TabStep
>   LinkToCaption        :: Text → Text → TabStep
>   LinkToOther          :: TabSection → Text → Text → TabStep
>   OpenRow              :: Text → TabStep
>   Unblocked            :: Text → TabStep
>   deriving (Eq, Ord, Show)

Lenses ----------------------------------------------------------------------------------------------------------------

> makeLenses ''TabCell
> makeLenses ''TabCellStyle
> makeLenses ''TabRow
> makeLenses ''TabSection

Logic -----------------------------------------------------------------------------------------------------------------

> renderTabs             :: [TabSection] → Text
> renderTabs tabs                          = T.concat $ map renderTab tabs
>
> renderTab              :: TabSection → Text
> renderTab tab                            = VB.foldl' renderCell T.empty cells
>   where
>     cells                                = VB.concatMap addReturn (tab ^. tiRows)
>     addReturn row                        = VB.snoc (row ^. rowCells) tcReturn 
>
> renderCell             :: Text → TabCell → Text
> renderCell tSoFar cell                   = tSoFar `T.append` rendered
>   where
>     width                                = cell ^. (cellStyle . cellWidth)
>     justification                        = cell ^. (cellStyle . cellJust)
>     rendered                             =
>       case justification of
>         JustLeft                         → T.justifyLeft width   ' ' (cell ^. cellText)
>         JustRight                        → T.justifyRight width  ' ' (cell ^. cellText)
>         JustCenter                       → T.center width        ' ' (cell ^. cellText)
>
> runSteps               :: [TabStep] → TabSection
> runSteps                                 = continueSteps defTab  
>
> continueSteps          :: TabSection → [TabStep] → TabSection
> continueSteps                            = foldl' cook                
>   where
>     cook               :: TabSection → TabStep → TabSection
>     cook tab step                        =
>       let
>         lastRow                          = VB.last $ tab ^. tiRows
>       in
>         eat tab step (VB.length (tab ^. tiRows) - 1, VB.length (lastRow ^. rowCells))
>
>     eat                :: TabSection → TabStep → (Int, Int) → TabSection
>     eat tab (AddCaptionL n t) cur        = addTextItem tab (tcsLeft n) t (Just cur)
>     eat tab (AddCaptionR n t) cur        = addTextItem tab (tcsRight n) t (Just cur)
>     eat tab (AddCaptionC n t) cur        = addTextItem tab (tcsCenter n) t (Just cur)
>     eat tab (AddItemL n t) _             = addTextItem tab (tcsLeft n) t Nothing
>     eat tab (AddItemR n t) _             = addTextItem tab (tcsRight n) t Nothing
>     eat tab (AddItemC n t) _             = addTextItem tab (tcsCenter n) t Nothing
>     eat tab (Blanks n) _                 = addTextItem tab (tcsLeft n) " " Nothing
>     eat tab (LinkToCaption tCaption tItem) _
>                                          = linkToCaption tab tab tCaption tItem
>     eat tab (LinkToOther other tCaption tItem) _
>                                          = linkToCaption tab other tCaption tItem
>     eat tab (OpenRow tag) _              = tab & (tiRows %~ flip VB.snoc (TabRow tag VB.empty))
>                                                . (tiCursor .~ 0)
>     eat tab (Unblocked t) _              = addCell tab (tcUnblocked t)
>
> linkToCaption          :: TabSection → TabSection → Text → Text → TabSection
> linkToCaption tab tabSrc tCaption tItem  = addCell tab' newCell
>   where
>     fName                                = "linkToCaption"
>
>     (ix, jx)                             =
>       fromMaybe
>         (invokeError $ T.unwords [fName, "Broken caption link in a TabSection", tCaption, tItem])
>         (tCaption `Map.lookup` (tabSrc ^. tiCellMap))
>
>     linkRow                              = (tabSrc ^. tiRows) VB.! ix
>     linkCell                             = (linkRow ^. rowCells) VB.! jx
>
>     diff                                 = (linkCell ^. cellStart) - (tab ^. tiCursor)
>
>     tab'
>       | diff == 0                        = tab
>       | diff < 0                         = error "bad TabSection"
>       | otherwise                        = addCell tab (tcBlanks diff)
>
>     newCell                              =
>       TabCell (linkCell ^. cellStyle) tItem (tab' ^. tiCursor)
>
> addTextItem            :: TabSection → TabCellStyle → Text → Maybe (Int, Int) → TabSection
> addTextItem tab style t mspot            = addCell (maybe tab spotTab mspot) newCell
>   where
>     spotTab spot                         = tab & (tiCellMap %~ Map.insert t spot)
>     newCell                              =
>       TabCell style t (tab ^. tiCursor)
>
> addCell                :: TabSection → TabCell → TabSection
> addCell tab cell                         =
>   let
>     rowIx              :: Int            = VB.length (tab ^. tiRows) - 1
>     oldRows                              = VB.slice 0 rowIx (tab ^. tiRows)
>     curRow                               = (tab ^. tiRows) VB.! rowIx
>     updatedRow                           = curRow & rowCells %~ (`VB.snoc` cell)
>
>     cell'                                = cell & cellStart .~ (tab ^. tiCursor)
>   in
>     tab & (tiRows .~ (oldRows `VB.snoc` updatedRow))
>         & (tiCursor +~ (cell' ^. cellStyle . cellWidth))

Boilerplate helpers ---------------------------------------------------------------------------------------------------

> tcsLeft, tcsRight, tcsCenter
>                        :: Int → TabCellStyle
> tcsLeft k                                = TabCellStyle k JustLeft
> tcsRight k                               = TabCellStyle k JustRight
> tcsCenter k                              = TabCellStyle k JustCenter
>
> tcReturn               :: TabCell
> tcReturn                                 = TabCell (tcsLeft 1) "\n" 0
> tcBlanks               :: Int → TabCell
> tcBlanks n                               = TabCell (tcsLeft n) " " 0
> tcUnblocked            :: Text → TabCell
> tcUnblocked t                            = TabCell (tcsLeft $ T.length t) t 0
>
> tSep                   :: TabSection     = runSteps [OpenRow "sep"]

The End