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
> import Data.Time
> import qualified Data.Vector.Strict      as VB
> import Euterpea.Music
> import PLib.Music.Passage
> import PLib.Music.Siren
> import PLib.Music.SirenWork
> import PLib.SoundFont.Directives
> import PLib.SoundFont.SFSpec
> import PLib.SoundFont.TabSection

Main legend for Passage report ========================================================================================

> legend                 :: TabSection
> legend                                   = runSteps "passage"
>   [  Row "#legend"
>    , Blanks 5
>    , CaptionL 30 "name"
>    , CaptionL 25 "instrument"
>    , CaptionL 14 "duration"
>    , CaptionL 10 "concert"
>    , CaptionL 12 "written"
>    , CaptionL 20 "params"
>    , CaptionL 10 "volume"]

summarize incoming passage ============================================================================================

> summarizeOnePassage     :: VB.Vector MekNote → Text
> summarizeOnePassage meks                 = T.concat $ map summarize (VB.toList meks)
>   where
>     summarize           :: MekNote → Text
>     summarize mek                        =
>       let
>         steps           :: [TabStep]     =
>           [  Row "#tab"
>            , Unblocked (T.show (mek.mSelfIndex, mek.mParams, mek.mPrimitive))
>            , Row "#white space"]
>       in
>         (renderTab . runSteps "summarize") steps
>
> writePassageReport      :: Directives → [Song] → IO ()
> writePassageReport dives songs           = do
>   tsStarted                              ← getZonedTime
>   CM.unless (null esSongs)               (writeReportByTabSections dives reportPassageName tsStarted (velos ++ esSongs))
>   where
>     esSongs                              = concatMap reportSong songs ++ [tSep]
>     velos                                = [runSteps "velos" (concatMap describe [PPP .. FFF] ++ [Row "#sep"])]
>       where
>         describe       :: StdLoudness → [TabStep]
>         describe loud                    =
>             [  Row "#loud"
>              , Blanks 9
>              , CaptionL 10 $ T.show loud
>              , CaptionL 4 " = "
>              , CaptionL 10 $ T.show (stdVelocity loud)]
>
>     reportSong         :: Song → [TabSection]
>     reportSong (Song name music _ _)     =
>       let
>         theName                          = runSteps "each"
>           [  Row "#each"
>            , CaptionC 80 name
>            , Row "#white space"]
>       in
>         theName : legend : reportSongPassages reportPassageNotes music
>
>     reportPassageNotes :: VB.Vector PassageNote → [TabSection]
>     reportPassageNotes vpn               =
>       let
>         steps          :: [TabStep]      = concatMap formPNotes (VB.toList vpn)
>       in
>         [runSteps "notes" steps | not (VB.null vpn)]
>
> formPNotes              :: PassageNote → [TabStep]
> formPNotes (PassageNote pc nad dur pWritten)
>                                          =
>     [  Row "#stuff"
>      , linkMaybe "name"         (fmap T.show (nad ^. nadName))
>      , linkMaybe "instrument"   (fmap T.show (pc ^. pcInst))
>      , linkTo "duration"        (T.show dur)
>      , linkTo "concert"         (T.show apConcert)
>      , linkTo "written"         (T.show pWritten)
>      , linkTo "volume"          (T.show (nad ^. nadVolume))]
>   where
>     linkMaybe          :: Text → Maybe Text → TabStep
>     linkMaybe link                       = maybe (Under legend link "") (Under legend link)
>     linkTo             :: Text → Text → TabStep
>     linkTo                               = Under legend
>
>     apConcert                            = if 0 == pc ^. pcXpo
>                                              then pWritten
>                                              else (pitch . (+ pc ^. pcXpo) . absPitch) pWritten

The End