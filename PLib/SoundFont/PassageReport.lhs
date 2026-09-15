> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE UnicodeSyntax #-}

PassageReport
William Clements
October 5, 2025

> module PLib.SoundFont.PassageReport (
>          summarizeOnePassage
>        , writePassageReport ) where
>
> import Control.Lens hiding ( element, strict )
> import qualified Control.Monad           as CM
> import Data.Text ( Text )
> import qualified Data.Text               as T
> import qualified Data.Vector.Strict      as VB
> import Euterpea.Music
> import PLib.Music.Passage
> import PLib.Music.Siren
> import PLib.Music.SirenWork
> import PLib.SoundFont.Directives
> import PLib.SoundFont.SFSpec
> import PLib.SoundFont.TabSection

summarize incoming passage ============================================================================================

> summarizeOnePassage     :: VB.Vector MekNote → Text
> summarizeOnePassage meks                 = T.concat $ map summarize (VB.toList meks)
>   where
>     summarize           :: MekNote → Text
>     summarize mek                        =
>       let
>         steps           :: [TabStep]     =
>           [  OpenRow "#tab"
>            , Unblocked (T.show (mek.mSelfIndex, mek.mParams, mek.mPrimitive))
>            , OpenRow "#white space"]
>       in
>         (renderTab . runSteps) steps
>
> writePassageReport      :: Directives → [Song] → IO ()
> writePassageReport dives songs           = do
>   CM.unless (null esSongs)               (writeReportByTabSections dives reportPassageName (velos ++ esSongs))
>   where
>     esSongs                              = concatMap reportSong songs ++ [tSep]
>     velos                                = [runSteps $ concatMap describe [PPP .. FFF] ++ [OpenRow "#sep"]]
>       where
>         describe       :: StdLoudness → [TabStep]
>         describe loud                    =
>             [  OpenRow "#loud"
>              , Blanks 9
>              , AddItemL 10 $ T.show loud
>              , AddItemL 4 " = "
>              , AddItemL 10 $ T.show (stdVelocity loud)]
>
>     reportSong         :: Song → [TabSection]
>     reportSong (Song name music _ _)         =
>       let
>         theName                          = runSteps
>           [  OpenRow "#each"
>            , AddItemC 80 name
>            , OpenRow "#white space"]
>       in
>         theName : formLegend : reportSongPassages reportPassageNotes music
>
>     reportPassageNotes :: VB.Vector PassageNote → [TabSection]
>     reportPassageNotes vpn               =
>       let
>         steps          :: [TabStep]      = concatMap formPNotes (VB.toList vpn)
>       in
>         ([runSteps steps | not (VB.null vpn)])
>         
>
> formLegend             :: TabSection
> formLegend                               =
>   runSteps
>     [OpenRow "#header"
>    , Blanks 5
>    , AddCaptionL 30 "name"
>    , AddCaptionL 25 "instrument"
>    , AddCaptionL 14 "duration"
>    , AddCaptionL 10 "concert"
>    , AddCaptionL 12 "written"
>    , AddCaptionL 20 "params"
>    , AddCaptionL 10 "volume"]
>
> formPNotes              :: PassageNote → [TabStep]
> formPNotes (PassageNote pc nad dur pWritten)
>                                          =
>     [  OpenRow "#stuff"
>      , linkMaybe "name"         (fmap T.show (nad ^. nadName))
>      , linkMaybe "instrument"   (fmap T.show (pc ^. pcInst))
>      , linkTo "duration"        (T.show dur)
>      , linkTo "concert"         (T.show apConcert)
>      , linkTo "written"         (T.show pWritten)
>      , linkTo "volume"          (T.show (nad ^. nadVolume))]
>   where
>     linkMaybe          :: Text → Maybe Text → TabStep
>     linkMaybe link                       = maybe (LinkToOther formLegend link "") (LinkToOther formLegend link)
>     linkTo             :: Text → Text → TabStep
>     linkTo                               = LinkToOther formLegend
>
>     apConcert                            = if 0 == pc ^. pcXpo
>                                              then pWritten
>                                              else (pitch . (+ pc ^. pcXpo) . absPitch) pWritten

The End