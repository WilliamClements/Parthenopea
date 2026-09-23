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
> import Data.Maybe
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
> import PLib.SoundFont.Utility

Main legend for Passage report ========================================================================================

> legend                 :: TabSection
> legend                                   = runSteps "passage"
>   [  Row Clear
>    , Blanks 5
>    , CaptionL 30 "name"
>    , CaptionL 25 "instrument"
>    , CaptionL 14 "duration"
>    , CaptionL 10 "concert"
>    , CaptionL 12 "written"
>    , CaptionL 30 "params"
>    , CaptionL 10 "volume"]

summarize incoming passage ============================================================================================

> summarizeOnePassage     :: VB.Vector MekNote → Text
> summarizeOnePassage meks                 = T.concat $ VB.toList $ VB.map summarize meks
>   where
>     summarize mek                        = (renderTab . runSteps "summarize")
>       [  Row Clear
>        , Unblocked (T.show (mek.mSelfIndex, mek.mParams, mek.mPrimitive))
>        , Row Clear]
>
> writePassageReport      :: Directives → [Song] → IO ()
> writePassageReport dives songs           = do
>   tsStarted                              ← getZonedTime
>   CM.unless (null esSongs)               
>     (writeReportByTabSections dives reportPassageName tsStarted (VB.fromList (Right velos : map Right esSongs)))
>   where
>     esSongs            :: [TabGroup]     = mapMaybe reportSong songs
>
>     reportSong (Song name music _ _)     =
>       let
>         theName                          = runSteps "each song"
>           [  Row Clear
>            , CaptionC 80 name
>            , Row Clear]
>         theResult                        = reportSongPassages reportPassageNotes music
>           where reportPassageNotes vpn = map emitPNotes (VB.toList vpn)
>       in
>         if null theResult
>           then Nothing
>           else Just $ TabGroup name (theName : legend : theResult)
>     velos                                =
>       let
>         describe       :: StdLoudness → TabSection
>         describe loud                    = runSteps "velos" 
>             [  Row Clear
>              , Blanks 9
>              , CaptionL 10 $ T.show loud
>              , CaptionL 4 " = "
>              , CaptionL 10 $ T.show (stdVelocity loud)]
>       in
>         TabGroup "velos" (map describe [PPP .. FFF]) 
>     emitPNotes (PassageNote pc nad dur pWritten)
>                                          =
>       let
>         linkMaybe link                   = maybe (Under legend link "") (Under legend link)
>         linkTo                           = Under legend
>         pConcert       :: Pitch          = (pitch . (+ pc ^. pcXpo) . absPitch) pWritten
>         tConcert       :: Text           = T.show pConcert
>         mtWritten      :: Maybe Text     = if 0 == pc ^. pcXpo
>                                              then Nothing
>                                              else (Just . T.show) pWritten
>         mtParams                         = fmap (T.show . VB.map (roundBy 100)) (nad ^. nadParams)
>       in
>         runSteps "PNotes"
>           [  Row Clear
>            , linkMaybe "name"                (fmap T.show (nad ^. nadName))
>            , linkMaybe "instrument"          (fmap T.show (pc ^. pcInst))
>            , linkTo "duration"               (showDuration dur)
>            , linkTo "concert"                tConcert
>            , linkMaybe "written"             mtWritten
>            , linkMaybe "params"              mtParams
>            , linkTo "volume"                 (T.show (nad ^. nadVolume))]

The End