> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE TemplateHaskell #-}
> {-# LANGUAGE UnicodeSyntax #-}

TabSection
William Clements
September 3, 2026

> module PLib.SoundFont.TabSection
>        (  renderTabGroup
>         , renderTab
>         , runSteps
>         , RowSide(..)
>         , TabSection(..)
>         , TabGroup(..)
>         , TabStep(..)
>         , tgName
>         , tgTabs
>         , tiName ) where
>
> import Data.Map.Strict ( Map )
> import qualified Data.Map.Strict         as Map
> import Data.Maybe
> import Data.Text ( Text )
> import qualified Data.Text               as T
> import qualified Data.Vector.Strict      as VB
> import Optics.Core
> import Optics.TH
> import PLib.SoundFont.Utility
  
Provide tabular output services =======================================================================================

Types -----------------------------------------------------------------------------------------------------------------

> data Justification where
>    JustLeft            :: Justification
>    JustRight           :: Justification
>    JustCenter          :: Justification
>    JustUnblocked       :: Justification
>    deriving (Enum, Show)
>
> data TabCellStyle                        =
>   TabCellStyle {
>     _cellWidth         :: Int
>   , _cellJust          :: Justification}
>   deriving Show
>
> data TabCell                             =
>   TabCell {
>     _cellStyle         :: TabCellStyle
>   , _cellText          :: Text
>   , _cellStart         :: Int}
>   deriving Show
>
> data RowSide                             =
>   Clear | Adjacent
>   deriving Show
>   
> data TabRow where
>   TabRow               :: {
>     _rowSide           :: RowSide
>   , _rowCells          :: VB.Vector TabCell} → TabRow
>   deriving Show
>
> data TabSection                          =
>   TabSection {
>     _tiName            :: Text
>   , _tiRows            :: [TabRow]
>   , _tiCellMap         :: Map Text (Int, Int)
>   , _tiCursor          :: Int}
>   deriving Show

> data TabGroup                            =
>   TabGroup {
>     _tgName            :: Text
>   , _tgTabs            :: VB.Vector TabSection}
>   deriving Show

> data TabStep where
>   Blanks               :: Int → TabStep
>   CaptionC             :: Int → Text → TabStep
>   CaptionL             :: Int → Text → TabStep
>   CaptionR             :: Int → Text → TabStep
>   CaptionU             :: Text → TabStep
>   Recaption            :: TabSection → Text → TabStep
>   Row                  :: RowSide → TabStep
>   Unblocked            :: Text → TabStep
>   Under                :: TabSection → Text → Text → TabStep
>   deriving Show

Lenses ----------------------------------------------------------------------------------------------------------------

> makeLenses ''TabCell
> makeLenses ''TabCellStyle
> makeLenses ''TabRow
> makeLenses ''TabSection
> makeLenses ''TabGroup

Logic -----------------------------------------------------------------------------------------------------------------

> renderTabGroup         :: TabGroup → Text
> renderTabGroup group                     = VB.foldl' combo T.empty (group ^. tgTabs)
>                                              where combo soFar tab = soFar `T.append` renderTab tab
>
> renderTab              :: TabSection → Text
> renderTab tab                            = VB.foldl' renderCell T.empty cells
>   where
>     cells                                = VB.concat (map addReturn (tab ^. tiRows))
>     addReturn row                        = VB.snoc (row ^. rowCells) tcReturn 
>
> renderCell             :: Text → TabCell → Text
> renderCell tSoFar (TabCell (TabCellStyle width justification) content _)
>                                          = tSoFar `T.append` rendered
>   where
>     rendered                             =
>       case justification of
>         JustCenter                       → T.center width        ' ' content
>         JustLeft                         → T.justifyLeft width   ' ' content
>         JustRight                        → T.justifyRight width  ' ' content
>         JustUnblocked                    →                           content
>
> runSteps               :: Text → [TabStep] → TabSection
> runSteps name steps                      =
>   let
>     tab_                                 = TabSection name [] Map.empty 0
>     tab                                  = continueSteps tab_ steps
>   in
>     profess
>       ((not . null) (tab ^. tiRows))
>       (T.unwords [fName, "no rows in", name])
>       tab
>   where
>     fName                                = "runSteps"
>
> continueSteps          :: TabSection → [TabStep] → TabSection
> continueSteps                            = foldl' cook
>   where
>     cook tab step                        =
>       let
>         lastRow                          = last $ tab ^. tiRows
>         cur                              = (length (tab ^. tiRows) - 1, VB.length (lastRow ^. rowCells))
>       in eat tab step cur
>
>     eat tab (Blanks n)           _       = addTextItem tab (tcsLeft n)               " " Nothing
>     eat tab (CaptionC n t)       cur     = addTextItem tab (tcsCenter n)             t   (Just cur)
>     eat tab (CaptionL n t)       cur     = addTextItem tab (tcsLeft n)               t   (Just cur)
>     eat tab (CaptionR n t)       cur     = addTextItem tab (tcsRight n)              t   (Just cur)
>     eat tab (CaptionU t)         cur     = addTextItem tab (tcsLeft (T.length t))    t   (Just cur)
>
>     eat tab (Recaption ts tCap)  _       = underCaption tab ts tCap Nothing
>     eat tab (Row side)           _       =
>       let
>         newRow                           = TabRow side VB.empty
>       in
>         tab & (tiRows %~ flip snoc newRow)
>             . (tiCursor .~ 0)
>     eat tab (Unblocked t) _              = addCell tab (tcUnblocked t)
>     eat tab (Under ts tCap tItem) _      = underCaption tab ts tCap (Just tItem)
>
> underCaption           :: TabSection → TabSection → Text → Maybe Text → TabSection
> underCaption tab tabSrc tCap mtItem      = addCell tab' newCell
>   where
>     fName                                = "underCaption"
>
>     (ix, jx)                             =
>       fromMaybe
>         (invokeError $ T.unwords [fName, "Broken caption link in a TabSection", tCap, tItem])
>         (tCap `Map.lookup` (tabSrc ^. tiCellMap))
>
>     linkRow                              =
>       profess
>         ((not . null) (tabSrc ^. tiRows))
>         (T.unwords [fName, "no rows"])
>         ((tabSrc ^. tiRows) !! ix)
>     linkCell                             =
>       profess
>         ((not . null) (linkRow ^. rowCells))
>         (T.unwords [fName, "no cells"])
>         (linkRow ^. rowCells) VB.! jx
>
>     diff                                 = (linkCell ^. cellStart) - (tab ^. tiCursor)
>
>     tab'
>       | diff == 0                        = tab
>       | diff < 0                         = invokeError $ T.unwords [fName, "bad Caption", tCap]
>       | otherwise                        = addCell tab (tcBlanks diff)
>
>     tItem                                = fromMaybe tCap mtItem
>     newCell                              =
>       TabCell (linkCell ^. cellStyle) tItem (tab' ^. tiCursor)
>
> addTextItem            :: TabSection → TabCellStyle → Text → Maybe (Int, Int) → TabSection
> addTextItem tab style t mspot            = addCell (maybe tab spotTab mspot) newCell
>   where
>     spotTab spot                         = tab & (tiCellMap %~ Map.insert t spot)
>     newCell                              = TabCell style t (tab ^. tiCursor)
>
> addCell                :: TabSection → TabCell → TabSection
> addCell tab cell_                        =
>   let
>     cell                                 = cell_ & (cellStart .~ (tab ^. tiCursor))
>     (oldRows, lastRow)                   = deJust fName (unsnoc (tab ^. tiRows))
>     updatedRow                           = lastRow  & (rowCells %~ (`VB.snoc` cell))
>   in
>     tab & (tiRows .~ snoc oldRows updatedRow)
>         & (tiCursor %~ (+ (cell ^. cellStyle % cellWidth)))
>   where
>     fName                                = "addCell"    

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

The End