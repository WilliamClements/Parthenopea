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
> import qualified Data.Vector.Strict      as VB
> import Euterpea.IO.MIDI.MEvent
> import Euterpea.Music
> import PLib.SoundFont.Utility
  
Utilities =============================================================================================================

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