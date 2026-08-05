> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE TemplateHaskell #-}
> {-# LANGUAGE UnicodeSyntax #-}

SirenWork
William Clements
August 3, 2026

> module PLib.Music.SirenWork where
>
> import Control.Lens hiding ( element )
> import qualified Data.Vector.Strict      as VB
> import Euterpea.IO.MIDI.MEvent
> import Euterpea.Music
  
Utilities =============================================================================================================

> data PContext                            =
>   PContext {
>     _pcInst            :: Maybe InstrumentName
>   , _pcXpo             :: AbsPitch}
>   deriving Show
> defPContext                              = PContext Nothing 0
>
> data NoteAttributeDigest                 =
>   NoteAttributeDigest {
>     _nadName           :: Maybe String
>   , _nadParams         :: Maybe (VB.Vector Double)
>   , _nadVolume         :: Maybe Volume}
>   deriving (Eq, Show)
> defNoteAttributeDigest                   = NoteAttributeDigest Nothing Nothing Nothing
>
> data PassageNote                         =
>   PassageNote {
>     _pnContext         :: PContext
>   , _pnNad             :: NoteAttributeDigest
>   , _pnDur             :: DurT
>   , _pnPitch           :: Pitch}
>   deriving Show
>
> makeLenses ''PassageNote
> makeLenses ''PContext
> makeLenses ''NoteAttributeDigest

The End