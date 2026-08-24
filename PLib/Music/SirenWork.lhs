> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE TemplateHaskell #-}
> {-# LANGUAGE UnicodeSyntax #-}

SirenWork
William Clements
August 3, 2026

> module PLib.Music.SirenWork where
>
> import Control.Lens hiding ( element )
> import Data.Map.Strict (Map)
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
> npiNames               :: VB.Vector T.Text
> npiNames                                = VB.generate 128 labor
>   where
>     labor              :: Int → T.Text
>     labor n
>       | n < 21                           = T.pack "illegal NPI pitch"
>       | n < 35                           = rangeNPI n
>       | n < 81                           = T.show (toEnum (n - 35)::PercussionSound)
>       | n < 108                          = rangeNPI n
>       | otherwise                        = T.pack "illegal NPI pitch"
>     rangeNPI           :: Int → T.Text
>     rangeNPI n                           =
>       case n of
>         21                               → T.pack "Brush Tap 1"
>         22                               → T.pack "Brush Tap 2"
>         23                               → T.pack "Brush Tap 3"
>         24                               → T.pack "Brush Tap 4"
>         25                               → T.pack "Brush Tap 5"
>         26                               → T.pack "Brush Tap 6"
>         27                               → T.pack "High Q"
>         28                               → T.pack "Whip / Slapstick"
>         29                               → T.pack "Scratch Push"
>         30                               → T.pack "Scratch Pull"
>         31                               → T.pack "Stick Click"
>         32                               → T.pack "Chirp"
>         33                               → T.pack "Metronome Click"
>         34                               → T.pack "Metronome Bell"
>         82                               → T.pack "Shaker"
>         83                               → T.pack "Sleigh Bell"
>         84                               → T.pack "Bell Tree"
>         85                               → T.pack "Castanets"
>         86                               → T.pack "Mute Surdo"
>         87                               → T.pack "Open Surdo"
>         _                                → T.pack "Custom Effect"
>
> showNPI                :: NPInstrumentName → String
> showNPI npi                              =
>   let
>     fName                                = "showNPI"
>     addendum           :: String         = "(" ++ show npi ++ ")"
>   in
>     profess
>       (0 <= npi && npi < 128)
>       (unwords [fName, show npi, "is a wild pitch - not a percussion type selector"])
>       (T.unpack (npiNames VB.! npi) ++ addendum)
>
> data NEvent = On | Off
>   deriving (Eq, Ord, Show)
>
> data NoteAttributeDigest                 =
>   NoteAttributeDigest {
>     _nadName           :: Maybe String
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
>     _songName          :: String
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