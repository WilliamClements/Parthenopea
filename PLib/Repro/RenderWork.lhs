> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE TemplateHaskell #-}
> {-# LANGUAGE UnicodeSyntax #-}

RenderWork
William Clements
October 16, 2026

> module PLib.Repro.RenderWork where
>
> import qualified Codec.Wav               as W
> import Data.Array.Unboxed                as UA
> import Data.Audio                        as A
> import Data.Int
> import Data.IntMap.Strict ( IntMap )
> import Data.Maybe
> import Data.Text (Text)
> import qualified Data.Text               as T
> import qualified Data.Vector.Unboxed     as VU
> import Euterpea.IO.Audio.Types
> import Euterpea.Music
> import Optics.Core
> import Optics.TH
> import PLib.SoundFont.Directives
> import PLib.SoundFont.Utility

common code for rendering Midi versus Euterpea ========================================================================================

Each note in a Performance is tagged with a unique NoteId, which
helps us keep track of the signal function associated with a note.

> type NoteId                              = Int

In this particular implementation, 'a' is the signal function that plays the given note.

> type Evt a                               = (Double, NoteEvt a) -- Timestamp in seconds, and the note event
> data NoteEvt a                           =   NoteStarted NoteId (InstrReturn a)
>                                            | NoteReleased NoteId
>                                            | NoteDead NoteId

Every instrument is a function that takes a duration, absolute
pitch, volume, and a list of parameters (Doubles).  What the function 
actually returns is implementation independent.

> type Instr a                             = Dur → AbsPitch → Volume → [Double] → InstrReturn a
> 
> type InstrMap a                          = [(InstrumentName, Instr a)]
>
> data InstrReturn a                       =
>   InstrReturn {
>      irLifetime        :: !Double
>    , irSf              :: !a}
>
> type RSF                                 = AudSF () (Double, Double)
>
> lookupInstr            :: InstrumentName → InstrMap a → Instr a
> lookupInstr ins im                       = fromMaybe (invokeError msg) (lookup ins im)
>   where
>     msg                                  =
>       T.unwords ["Instrument", T.show ins, "does not have a matching Instr in the supplied InstrMap."]
>
> outputVecToWav         :: Directives → Text → VU.Vector (Double, Double) → IO ()
> outputVecToWav dives name vecDD          = do
>   let donorm                             = dives.synthSwitches.normalizingOutput
>   let
>     maxabs             :: Double         = VU.foldl' inabs 0 vecDD
>       where inabs accum sample           = max accum (uncurry max (sample & both %~ abs))
>   let fact                               = if not donorm
>                                              then 0.999
>                                              else 0.999 / maxabs
>   let vecI             :: VU.Vector Int32
>                                          = collapseVector fact vecDD
>   let aud = Audio { sampleRate           = fromIntegral stdSampleRate44_100,
>                     channelNumber        = 2,
>                     sampleData           = vectorToUArray vecI }
>   W.exportFile (T.unpack (name `T.append` ".wav")) aud
>   where
>     vectorToUArray     :: ∀ e . (VU.Unbox e, UA.IArray UA.UArray e) ⇒ VU.Vector e → UA.UArray Int e
>     vectorToUArray vec                   =
>       let
>         len                              = VU.length vec
>       in
>         UA.array (0, len - 1) [ (i, vec VU.! i) | i ← [0 .. len - 1] ]
>
>     collapseVector     :: Double → VU.Vector (Double, Double) → VU.Vector Int32
>     collapseVector fact vec              =
>       let
>         nextTick n                       = (v, n + 1)
>           where
>             (aL, aR)                     = vec VU.! (n `div` 2)
>             v          :: Int32          = if even n
>                                              then (fromSample . (*fact)) aL
>                                              else (fromSample . (*fact)) aR
>       in
>         VU.unfoldrExactN (2 * VU.length vec) nextTick 0
>
> data RenderBlock                         =
>   RenderBlock {
>     _rbNumChannels     :: Int -- should always be two; maybe support one later for efficiency
>   , _rbNumPoints       :: Int -- the size of the sample = duration of the note in ticks
>   , _rbMyTick          :: Int -- the tick at which this note was started
>   , _rbSample          :: Either (VU.Vector Double) (VU.Vector (Double, Double))}
>   deriving Show
>
> data RenderSeed                          =
>   RenderSeed {
>     _rsCurrentTick     :: Int
>   , _rsEvts            :: [Evt RSF]
>   , _rsMap             :: IntMap RenderBlock}
>
> makeLenses ''RenderBlock
> makeLenses ''RenderSeed


The End