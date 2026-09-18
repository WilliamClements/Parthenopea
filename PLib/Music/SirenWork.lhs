> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE TemplateHaskell #-}
> {-# LANGUAGE UnicodeSyntax #-}

SirenWork
William Clements
August 3, 2026

> module PLib.Music.SirenWork where
>
> import Control.Lens hiding ( element )
> import Data.Map.Strict ( Map )
> import Data.Text (Text)
> import qualified Data.Text               as T
> import qualified Data.Vector.Strict      as VB
> import Euterpea.IO.MIDI.MEvent
> import Euterpea.Music
> import PLib.SoundFont.Utility
  
Utilities =============================================================================================================

> type NPInstrumentName                    = Int
> type GMKind                              = Either InstrumentName NPInstrumentName
> type KeyNumber                           = AbsPitch
> type Velocity                            = Volume
>
> npiNames               :: VB.Vector Text
> npiNames                                = VB.generate 128 labor
>   where
>     labor n
>       | n < 21                           = "illegal NPI pitch"
>       | n < 35                           = rangeNPI n
>       | n < 82                           = T.show (toEnum (n - 35)::PercussionSound)
>       | n <= 108                         = rangeNPI n
>       | otherwise                        = "illegal NPI pitch"
>     rangeNPI n                           =
>       case n of
>         21                               → "Brush Tap 1"
>         22                               → "Brush Tap 2"
>         23                               → "Brush Tap 3"
>         24                               → "Brush Tap 4"
>         25                               → "Brush Tap 5"
>         26                               → "Brush Tap 6"
>         27                               → "High Q"
>         28                               → "Whip / Slapstick"
>         29                               → "Scratch Push"
>         30                               → "Scratch Pull"
>         31                               → "Stick Click"
>         32                               → "Chirp"
>         33                               → "Metronome Click"
>         34                               → "Metronome Bell"
>         82                               → "Shaker"
>         83                               → "Sleigh Bell"
>         84                               → "Bell Tree"
>         85                               → "Castanets"
>         86                               → "Mute Surdo"
>         87                               → "Open Surdo"
>         _                                → "Custom Effect"
>
> showNPI                :: NPInstrumentName → Text
> showNPI npi                              =
>   let
>     fName                                = "showNPI"
>     addendum           :: Text           = "(p" `T.append` T.show npi `T.append` ")"
>   in
>     profess
>       (0 <= npi && npi < 128)
>       (T.unwords [fName, T.show npi, "is a wild pitch - not a percussion type selector"])
>       ((npiNames VB.! npi) `T.append` addendum)
>
> data NEvent = On | Off
>   deriving (Eq, Ord, Show)
>
> data NoteAttributeDigest                 =
>   NoteAttributeDigest {
>     _nadName           :: Maybe Text
>   , _nadParams         :: Maybe (VB.Vector Double)
>   , _nadVolume         :: Maybe Volume}
>   deriving (Eq, Show)
> defNoteAttributeDigest                   = NoteAttributeDigest Nothing Nothing Nothing
>
> data NoteMsg                             =
>   NoteMsg {
>     _smTime            :: Rational
>   , _smPitch           :: AbsPitch
>   , _smVelocity        :: Volume
>   , _smInstId          :: Int
>   , _smOnOff           :: NEvent}
>   deriving (Eq, Ord, Show)
>
> data PassageNote                         =
>   PassageNote {
>     _pnContext         :: PContext
>   , _pnNad             :: NoteAttributeDigest
>   , _pnDur             :: DurT
>   , _pnPitch           :: Pitch}
>   deriving Show
>
> data PContext                            =
>   PContext {
>     _pcInst            :: Maybe InstrumentName
>   , _pcXpo             :: AbsPitch}
>   deriving Show
> defPContext                              = PContext Nothing 0
>
> data Shred                               =
>   Shred {
>     _shLowNote         :: (AbsPitch, Double)
>   , _shHighNote        :: (AbsPitch, Double)
>   , _shCount           :: Int}
>   deriving (Eq, Ord, Show)
>
> data SimpleMsg = SE (Rational, AbsPitch, Volume, Int, NEvent) | T (Rational, Rational)
>   deriving (Eq, Show)
> instance Ord SimpleMsg where
>   compare (SE (t, _, _, _, _)) (SE (t', _, _, _, _))       = compare t t'
>   compare (T (t, _))           (SE (t', _, _, _, _))       = compare t t'
>   compare (SE (t, _, _, _, _)) (T (t', _))                 = compare t t'
>   compare (T (t, _))           (T (t', _))                 = compare t t'

> data Song                                =
>   Song {
>     _songName          :: Text
>   , _songMusic         :: Music1
>   , _shreds            :: Map GMKind Shred
>   , _songNoteMsgs      :: [[NoteMsg]]}
>
> makeLenses ''NoteAttributeDigest
> makeLenses ''NoteMsg
> makeLenses ''PassageNote
> makeLenses ''PContext
> makeLenses ''Shred
> makeLenses ''Song

The End