> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE TemplateHaskell #-}
> {-# LANGUAGE UnicodeSyntax #-}

TabOutput
William Clements
September 3, 2026

> module PLib.SoundFont.TabOutput where
>
> import Control.Lens
> import Data.Map.Strict (Map)
> import qualified Data.Map.Strict         as Map
> import Data.Maybe
> import Data.Text ( Text )
> import qualified Data.Text               as T
> import qualified Data.Text.IO            as TIO
> import qualified Data.Vector.Strict      as VB

Provide tabular output services =======================================================================================

Types -----------------------------------------------------------------------------------------------------------------

> data Justification                       = JustLeft | JustRight | JustCenter
>   deriving (Enum, Eq, Show)
>
> data TabCellStyle                        =
>   TabCellStyle {
>     _cellWidth         :: Int
>   , _cellJust          :: Justification}
>   deriving (Eq, Show)
> defTabCellStyle        :: TabCellStyle
> defTabCellStyle                          = TabCellStyle 0 JustLeft
>
> data TabCell                             =
>   TabCell {
>     _cellStyle         :: TabCellStyle
>   , _cellText          :: Text
>   , _cellStart         :: Int}
>   deriving (Eq, Show)
> defTabCell          :: TabCell
> defTabCell                              = TabCell defTabCellStyle T.empty 0
>
> data TabRow where
>   TabRow :: {_rowId :: Text, _rowCells :: VB.Vector TabCell} → TabRow
>   deriving (Eq, Show)
>
> data TabItself                           =
>   TabItself {
>     _tiRows            :: VB.Vector TabRow
>   , _tiCellMap         :: Map Text (Int, Int)
>   , _tiCursor          :: Int}
>   deriving (Eq, Show)
> defTabItself          :: TabItself
> defTabItself                             = TabItself VB.empty Map.empty 0

Lenses ----------------------------------------------------------------------------------------------------------------

> makeLenses ''TabCellStyle
> makeLenses ''TabCell
> makeLenses ''TabRow
> makeLenses ''TabItself

Logic -----------------------------------------------------------------------------------------------------------------

> data TabStepper where
>   OpenLine             :: Text → TabStepper
>
>   AddCaptionL          :: Int → Text → TabStepper
>   AddCaptionR          :: Int → Text → TabStepper
>   AddCaptionC          :: Int → Text → TabStepper
>
>   LinkToCaption        :: Text → Text → TabStepper
>
>   AddItemL             :: Int → Text → TabStepper
>   AddItemR             :: Int → Text → TabStepper
>   AddItemC             :: Int → Text → TabStepper
>   deriving (Eq, Show)
>
> addCell                :: TabItself → TabCell → TabItself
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
>
> tabOutput              :: TabItself → IO ()
> tabOutput tab                            = TIO.putStrLn $ renderOutput tab 
>
> renderOutput           :: TabItself → Text
> renderOutput tab                         = T.concat $ map renderCell cells
>   where
>     addReturn          :: TabRow → VB.Vector TabCell
>     addReturn row                        = VB.snoc (row ^. rowCells) tcReturn 
>     cells              :: [TabCell]      = VB.toList $ VB.concatMap addReturn (tab ^. tiRows)
>
> renderCell :: TabCell → Text
> renderCell cell                          = rendered
>   where
>     width                                = cell ^. (cellStyle . cellWidth)
>     justification                        = cell ^. (cellStyle . cellJust)
>     rendered                             =
>       case justification of
>         JustLeft                         → T.justifyLeft width   ' ' (cell ^. cellText)
>         JustRight                        → T.justifyRight width  ' ' (cell ^. cellText)
>         JustCenter                       → T.center width        ' ' (cell ^. cellText)
>
> outputUnblocked        :: Text → IO ()
> outputUnblocked txt                      =
>   let
>     tab                                  = applySteppers defTabItself [OpenLine "unblocked", AddCaptionL (T.length txt) txt]
>   in
>     tabOutput tab
>
> applySteppers          :: TabItself → [TabStepper] → TabItself
> applySteppers                            = foldl' cook                
>   where
>     cook               :: TabItself → TabStepper → TabItself
>     cook tab cons                        =
>       let
>         lastIx                           = VB.length (tab ^. tiRows) - 1
>         lastRow                          = VB.last   $ tab ^. tiRows
>         lastJx                           = VB.length $ lastRow ^. rowCells
>       in
>         eat tab cons (lastIx, lastJx)
>
>     eat                :: TabItself → TabStepper → (Int, Int) → TabItself
>     eat tab (OpenLine t) _               = tab & (tiRows %~ flip VB.snoc (TabRow t VB.empty))
>                                                . (tiCursor .~ 0)

>     eat tab (AddCaptionL n t) cur        = addCaption tab (tcsLeft n) t cur
>     eat tab (AddCaptionR n t) cur        = addCaption tab (tcsRight n) t cur
>     eat tab (AddCaptionC n t) cur        = addCaption tab (tcsCenter n) t cur
>
>     eat tab (LinkToCaption tCaption tItem) _
>                                          = linkToCaption tab tCaption tItem
>
>     eat tab (AddItemL n t) _             = addItem tab (tcsLeft n) t
>     eat tab (AddItemR n t) _             = addItem tab (tcsRight n) t
>     eat tab (AddItemC n t) _             = addItem tab (tcsCenter n) t
>
> addCaption             :: TabItself → TabCellStyle → Text → (Int, Int) → TabItself
> addCaption tab style t (ix, jx)          = addCell tab' newCell
>   where
>     newCell                              = defTabCell
>                                              & (cellStyle .~ style)
>                                              . (cellText .~ t)
>     tab'                                 = tab & (tiCellMap %~ Map.insert t (ix, jx))
>
> linkToCaption          :: TabItself → Text → Text → TabItself
> linkToCaption tab tCaption tItem         = addCell tab'' newCell
>   where
>     (ix, jx)                             = fromMaybe
>                                              (error "Broken link in a TabItself")
>                                              (tCaption `Map.lookup` (tab ^. tiCellMap))
>
>     linkRow                              = (tab ^. tiRows) VB.! ix
>     linkCell                             = (linkRow ^. rowCells) VB.! jx
>
>     effStart                             = max (linkCell ^. cellStart) (tab ^. tiCursor)
>     diff                                 = effStart - (tab ^. tiCursor)
>
>     tab'                                 = tab & (tiCursor .~ effStart)
>     tab''                                = if diff > 0
>                                              then addCell tab' (tcBlanks diff)
>                                              else tab'
>
>     newCell                              = defTabCell
>                                              & (cellStyle .~ (linkCell ^. cellStyle))
>                                              . (cellText .~ tItem)
>                                              . (cellStart .~ effStart)
>
> addItem                :: TabItself → TabCellStyle → Text → TabItself
> addItem tab style t                      = addCell tab newCell
>   where
>     newCell                              = defTabCell
>                                              & (cellStyle .~ style)
>                                              . (cellText .~ t)
>
> tcsLeft, tcsRight, tcsCenter
>                        :: Int → TabCellStyle
> tcsLeft k                                = TabCellStyle k JustLeft
> tcsRight k                               = TabCellStyle k JustRight
> tcsCenter k                              = TabCellStyle k JustCenter
>
> tcReturn               :: TabCell
> tcBlanks               :: Int → TabCell 
> tcReturn                                 = TabCell (tcsLeft 1) "\n" 0
> tcBlanks n                               = TabCell (tcsLeft n) " " 0

The End