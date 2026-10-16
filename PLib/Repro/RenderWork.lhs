> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE UnicodeSyntax #-}

RenderWork
William Clements
October 16, 2026

> module PLib.Repro.RenderWork where
>
> import Data.Maybe
> import qualified Data.Text               as T
> import Euterpea.Music
> import PLib.SoundFont.Utility

common code for rendering Midi versus Euterpea ========================================================================================

Each note in a Performance is tagged with a unique NoteId, which
helps us keep track of the signal function associated with a note.

> type NoteId                              = Int

In this particular implementation, 'a' is the signal function that plays the given note.

> type Evt a                               = (Double, NoteEvt a) -- Timestamp in seconds, and the note event
> data NoteEvt a                           =   NoteStarted NoteId (Double, a)
>                                            | NoteReleased NoteId
>                                            | NoteDead NoteId

Every instrument is a function that takes a duration, absolute
pitch, volume, and a list of parameters (Doubles).  What the function 
actually returns is implementation independent.

> type Instr a                             = Dur → AbsPitch → Volume → [Double] → (Double, a)
> 
> type InstrMap a                          = [(InstrumentName, Instr a)]
> 
> lookupInstr            :: InstrumentName → InstrMap a → Instr a
> lookupInstr ins im                       = fromMaybe (invokeError msg) (lookup ins im)
>   where
>     msg                                  =
>       T.unwords ["Instrument", T.show ins, "does not have a matching Instr in the supplied InstrMap."]


The End