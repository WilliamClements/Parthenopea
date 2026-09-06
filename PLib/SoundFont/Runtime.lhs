> {-# LANGUAGE Arrows #-}
> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE UnicodeSyntax #-}

Runtime
William Clements
February 1, 2025

> module PLib.SoundFont.Runtime (
>          buildRuntime
>        , SFFileBoot(..)
>        , SFFileRuntime(..)
>        , SFRuntime(..) ) where
>
> import qualified Control.Monad           as CM
> import qualified Data.Bifunctor          as BF
> import qualified Data.IntMap.Lazy        as LazyI
> import Data.IntMap.Strict ( IntMap )
> import qualified Data.IntMap.Strict      as IntMap
> import Data.IntSet (IntSet )
> import qualified Data.IntSet             as IntSet
> import Data.List
> import Data.Map.Strict ( Map )
> import qualified Data.Map.Strict         as Map
> import Data.Maybe
> import Data.Ord ( Down(Down) )
> import Data.Set ( Set )
> import qualified Data.Set                as Set
> import qualified Data.Text               as T
> import qualified Data.Vector.Strict      as VB
> import qualified Data.Vector.Unboxed     as VU
> import Euterpea.IO.Audio.Basics ( outA )
> import Euterpea.IO.Audio.Render ( Instr )
> import Euterpea.IO.Audio.Types ( AudRate, Stereo, Clock, Signal )
> import Euterpea.Music
> import PLib.Debug
> import PLib.Music.Siren
> import PLib.Music.SirenWork
> import PLib.Repro.Smashing
> import PLib.Repro.Synthesizer ( eutSynthesize )
> import PLib.Repro.Zone
> import PLib.SoundFont.Boot
> import PLib.SoundFont.BootWork
> import PLib.SoundFont.Directives
> import PLib.SoundFont.ScanReport ( writeScanReport )
> import PLib.SoundFont.Scoring
> import PLib.SoundFont.SFSpec
> import PLib.SoundFont.TournamentReport ( writeTournamentReport )
> import PLib.SoundFont.Utility
  
> data SFRuntime                           =
>   SFRuntime {
>     zDirectives        :: Directives
>   , zRoster            :: ([InstrumentName], [NPInstrumentName])
>   , zWinners           :: (Map InstrumentName GMChoices, Map NPInstrumentName GMChoices)
>   , zRuntimeFiles      :: IntMap SFFileRuntime         {- [FileIndex → SFFileRuntime]   -}
>   , zInstrumentMap     :: [(InstrumentName, Instr (Stereo AudRate))]}
> instance Show SFRuntime where
>   show runt                 =
>     unwords ["SFRuntime (#files, #insts)", show (length runt.zRuntimeFiles, length runt.zInstrumentMap)]
> instance Show SFFileRuntime where
>   show sffile                            =
>     unwords [  "SFFileRuntime"
>              , show sffile.zPerInstrument]

cache SoundFont data that is only needed for Runtime ==================================================================

> buildRuntime           :: Directives → ([InstrumentName], [NPInstrumentName]) → VB.Vector SFFileBoot → IO SFRuntime
> buildRuntime dives rost vFilesBoot_      = do
>   (vFilesBoot, FileSurvey _ perIs matches rd)
>                                          ← surveyInstruments dives rost vFilesBoot_
>
>   (candI, candP)                         ← proposeCandidates dives rost (VB.map zPreZonesBoot vFilesBoot)
>                                                                perIs matches
>   let (sortedI, sortedP)                 = BF.bimap
>                                              (Map.map (sortOn (Down . pScore . pArtifactGrade)))
>                                              (Map.map (sortOn (Down . pScore . pArtifactGrade)))
>                                              (candI, candP)
>
>   CM.when (dives.dReportVerbosity.dForTournament > 0)     (writeTournamentReport dives vFilesBoot (sortedI, sortedP))
>   ((wonI, wonP), rd')                    ← establishWinners rost (sortedI, sortedP) rd
>   CM.when (dives.dReportVerbosity.dForScan > 0)           (writeScanReport dives vFilesBoot rd')
>
>   let actions          :: IntMap IntSet  = makeActions (wonI, wonP)
>   let runtimeFiles                       = equipRuntime vFilesBoot perIs actions
>   let prerunt                            =
>         SFRuntime
>           dives
>           rost
>           (wonI, wonP)
>           runtimeFiles
>           []
>   instrumentMap                          ← prepareInstruments prerunt (wonI, wonP)
>   return prerunt{zInstrumentMap = instrumentMap}
>   where
  
"actions" =============================================================================================================
           map FileIndex into [InstIndex] so we can tell:
             1. which SoundFont files are actually needed
             2. what instruments need to be preserved from each file

>     makeActions        :: (Map InstrumentName GMChoices, Map NPInstrumentName GMChoices)
>                           → IntMap IntSet              {- [FileIndex → [InstIndex]]     -}
>     makeActions (wonI, wonP)             = Set.foldl' selectI IntMap.empty (extract wonI `Set.union` extract wonP)
>       where
>         extract        :: Map k GMChoices → Set PerGMKey
>         extract                          =
>           let
>             buildUp s (GMChoices _ mpergm _)
>                                          = maybe s append mpergm
>                                              where append pergm = Set.insert pergm s
>           in
>             Map.foldl' buildUp Set.empty
>         selectI        :: IntMap IntSet → PerGMKey → IntMap IntSet
>         selectI m pergm                  =
>           let
>             newAction                    = IntSet.singleton $ fromIntegral pergm.pgkwInst
>           in
>             IntMap.insertWith IntSet.union pergm.pgkwFile newAction m
  
"supply" ==============================================================================================================
           transfer data from SFFileBoot collection to SFFileRuntime collection
           the former needs lots of space and the latter benefits from data compactness

>     equipRuntime         :: VB.Vector SFFileBoot → Map PerGMKey PerInstrument → IntMap IntSet → IntMap SFFileRuntime
>     equipRuntime vFiles perIs actions    = IntMap.fromList $ mapMaybe equipOne (VB.toList vFiles)
>       where
>         equipOne         :: SFFileBoot → Maybe (Int, SFFileRuntime)
>         equipOne sffile                  = sffile.zWordFBoot `IntMap.lookup` actions >>= runtimeize sffile
>
>         runtimeize sffile insts          =    
>           let
>             getPerI inst                 = perIs Map.! stdPerGMKey sffile.zWordFBoot inst
>
>             newPerI                      = IntMap.fromSet getPerI insts
>             pzdb                         = 
>               if doCopyPzdb
>                 then IntSet.foldl'      doSave   LazyI.empty          targets
>                 else LazyI.foldlWithKey doUpdate sffile.zPreZonesBoot sffile.zPreZonesBoot
>               where
>                 targets                  = IntSet.foldl' lump IntSet.empty insts
>                                              where lump m i = IntSet.union m (allBixen (newPerI IntMap.! i))
>                 resolve pz               = pz{pzRecon = Just $ resolvePreZone dives pz}
>                 doSave m bix             =
>                   let
>                     pz                   = sffile.zPreZonesBoot LazyI.! bix
>                   in
>                     LazyI.insert bix (resolve pz) m
>                 doUpdate m bix pz        =
>                   let
>                     keep _               = if bix `IntSet.member` targets
>                                              then (Just . resolve) pz
>                                              else Nothing
>                   in
>                     LazyI.update keep bix m
>           in
>             Just ( sffile.zWordFBoot
>                  , SFFileRuntime 
>                      sffile.zWordFBoot
>                      newPerI
>                      pzdb
>                      sffile.zSquirrelDB)

define signal functions and instrument maps to support rendering ======================================================

> prepareInstruments     :: SFRuntime
>                           → (Map InstrumentName GMChoices, Map NPInstrumentName GMChoices)
>                           → IO [(InstrumentName, Instr (Stereo AudRate))]
> prepareInstruments runt choices          = do
>     return $ (Percussion, assignPercussion) : imap
>   where
>     (zI, zP)                             = BF.bimap middle middle choices
>                                              where middle = Map.mapMaybe (\gmr → gmr.gmPerGMKey)
>     imap                                 = Map.foldrWithKey imapFolder [] zI
>     pmap                                 = Map.foldrWithKey pmapFolder [] zP
>
>     imapFolder kind _ target             = (kind, assignInstrument (zI Map.! kind)) : target
>     pmapFolder kind _ target             = (kind, (pergm.pgkwFile, pergm.pgkwInst)) : target
>                                              where pergm = zP Map.! kind
>
>     assignInstrument   :: ∀ p . Clock p ⇒ PerGMKey → Instr (Stereo p)
>     assignInstrument pergm durI pch vol params
>                                          =
>       proc _ → do
>         (zL, zR)                         ← instrumentSF runt pergm durI pch vol params ⤙ ()
>         outA                             ⤙ (zL, zR)
>
>     assignPercussion   :: ∀ p . Clock p ⇒ Instr (Stereo p)
>     assignPercussion pDur pch vol ps     = assignInstrument pergm pDur pch vol ps
>       where
>         kind                             = forcePitchToNPI pch
>         (wF, wI)                         = fromMaybe
>                                              (invokeError errorMsg)
>                                              (lookup kind pmap)
>         pergm                            = stdPerGMKey wF (fromIntegral wI)
>         errorMsg                         =
>           T.unwords ["Percussion does not have", T.show kind, "in the supplied pmap."]
>
> instrumentSF           :: ∀ p . Clock p ⇒
>                           SFRuntime
>                           → PerGMKey
>                           → Dur
>                           → AbsPitch
>                           → Volume
>                           → [Double]
>                           → Signal p () (Double, Double)
> instrumentSF runt pergm durI pchIn volIn ps
>   | traceIf trace_ISF False              = undefined
>   | otherwise                            = eutSynthesize
>                                              sw
>                                              (reconX, mreconX)
>                                              noon
>                                              (VB.fromList ps)
>                                              reconX.rSampleRate
>                                              durI
>                                              sffile.zSampleDB 
>   where
>     fName_                               = "instrumentSF"
>     trace_ISF                            =
>       T.unwords [fName_, T.show (pergm.pgkwFile, pergm.pgkwInst), T.show (pchIn, volIn)]
>
>     dives                                = runt.zDirectives
>     sw                                   = dives.synthSwitches
>
>     sffile                               = runt.zRuntimeFiles IntMap.! pergm.pgkwFile
>     perI                                 = sffile.zPerInstrument IntMap.! fromIntegral pergm.pgkwInst
>
>     noon                                 = carefulNoteOn dives.hackWildMidiValues volIn pchIn
>
>     (reconX, mreconX)                    =
>       case eyeOnTheFly of
>         Left pz                          → (receiveRecon sw pz noon, Nothing)
>         Right (pzL, pzR)                 → (reconL, Just $ copyRoot reconL reconR)
>           where
>             reconL                       = receiveRecon sw pzL noon
>             reconR                       = receiveRecon sw pzR noon
>
>             copyRoot r1 r2               = r2{rRootKey                    = r1.rRootKey
>                                              , rPitchCorrection           = r1.rPitchCorrection}

zone selection for rendering ==========================================================================================

>     eyeOnTheFly        :: Either PreZone (PreZone, PreZone)
>     eyeOnTheFly
>       | traceIf trace_EOTF False         = undefined
>       | null sm.smashSpaces              = invokeError $ T.unwords [fName, T.show sm, "has no subspaces"]
>       | spL < 0 || cntL <= 0 || spR < 0 || cntR <= 0
>                                          =
>         invokeError $ T.unwords [fName, T.show noon, "cell contains nonsense"
>                                       , T.show ((spL, cntL), (spR, cntR))
>                                       , T.show sm.smashStats]
>       | isNothing foundL || isNothing foundR
>                                          = invokeError $ T.unwords [fName, "spL, spR"
>                                                                  , T.show (spL, spR)
>                                                                  , "not both present in"
>                                                                  , T.show (allBixen perI)] 
>       | pzL.pzRecon == pzR.pzRecon       = Left pzL
>       | otherwise                        = Right (pzL, pzR)
>       where
>         fName                            = T.unwords [fName_, "eyeOnTheFly"]
>         trace_EOTF                       = T.unwords [fName, T.show (spL, spR), sm.smashTag]
>
>         sm                               = perI.pSmashing
>         (index1, index2)                 = noonAsCoords noon
>
>         ((spL, cntL), (spR, cntR))       = if dives.hackWildJumps
>                                              then useTwoLookupCells
>                                              else useOneGetLeafCells
>           where
>             useTwoLookupCells            = (lookupCell index1 sm, lookupCell index2 sm)
>             useOneGetLeafCells           =
>               let
>                 vu                       = getLeafCells index1 sm
>                 lvu                      = VU.length vu
>               in
>                 profess
>                   (lvu == 2)
>                   (T.unwords [fName, "Leaf dimension", T.show lvu, "not two!?!"])
>                   (vu VU.! 0, vu VU.! 1)
>         foundL                           = fromIntegral spL `LazyI.lookup` sffile.zPreZonesRuntime
>         foundR                           = fromIntegral spR `LazyI.lookup` sffile.zPreZonesRuntime
>
>         pzL                              = deJust fName foundL
>         pzR                              = deJust fName foundR

flag to choose algorithm when preparing pzdb for Runtime use ==========================================================
    True : copy all used pzs from old to new
    False : do a deletion fold to erase unused pzs

    Which is better? I did not measure anything, but recommend deploying the more space efficient method, especially
    lower thunk bloat! (OTOH since I am using strict maps that part may be a wash.) I guessed deletion would be better.
    Also keep in mind that the used portion will be generally much smaller than the unused. 

> doCopyPzdb                               = False

The End