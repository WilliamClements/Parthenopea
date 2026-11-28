> {-# LANGUAGE NumericUnderscores #-}
> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE UnicodeSyntax #-}

Boot
William Clements
January 21, 2025

> module PLib.SoundFont.Boot ( surveyInstruments ) where
>
> import qualified Codec.SoundFont         as F
> import Control.Applicative
> import Control.Lens hiding ( element )
> import Data.Array.Unboxed
> import qualified Data.Audio              as A
> import Data.Either
> import qualified Data.IntMap.Lazy        as LazyI
> import Data.IntMap.Strict ( IntMap )
> import qualified Data.IntMap.Strict      as IntMap
> import Data.IntSet ( IntSet )
> import qualified Data.IntSet             as IntSet
> import Data.List 
> import qualified Data.Map.Lazy           as Lazy
> import Data.Map.Strict ( Map )
> import qualified Data.Map.Strict         as Map
> import Data.Maybe
> import Data.Ratio ( (%) )
> import Data.Text ( Text )
> import qualified Data.Text               as T
> import qualified Data.Text.IO            as TIO
> import qualified Data.Vector.Strict      as VB
> import Euterpea.Music ( InstrumentName )
> import Numeric ( showHex )
> import PLib.Debug
> import PLib.Music.SirenWork
> import PLib.Repro.Modulation
> import PLib.Repro.Smashing
> import PLib.Repro.Zone
> import PLib.SoundFont.BootWork
> import PLib.SoundFont.Directives
> import PLib.SoundFont.Scoring
> import PLib.SoundFont.SFSpec
> import PLib.SoundFont.TabSection
> import PLib.SoundFont.TournamentReport
> import PLib.SoundFont.Utility

a Boot problematic ====================================================================================================

Each stage interface function takes FileWork and returns modified FileWork. 

(1) reorg stage depends on previously computed smashups, but, for the absorption leader, arranges to later generate
smashup to reflect the new zonage.

(2) Fast to modify smashups when incrementally adding zones. But to REMOVE a zone means expensively recomputing.

(3) two resources in jeopardy - zone owners and instrument smashups - see clean and shrink tasks

(4) supporting cross instrument pairing adds complexity

(5) How does _crossInstrumentPairing_ interact with _doAbsorption_?
a...If both True, a valid cross instrument pairing can still work even if absorption didn't fix it
b...If both False, easy, just don't do either
c...If cross True, absorption False, cross pairing only accomplished explicitly (honoring well-formed crossings)
d...If cross False, absorption True, cross pairing only accomplished implicitly (no longer crossing after absorption)

(Mostly ignoring dispo contribution as it is unproblematic)

   *preSample*    caches file's Sample Headers
   *smell*        creates SHdr-level stereo Partner map, based on preSampleCache
   *instrument*   creates the zrec collection (IntMap InstZoneRecord) based on file's Instrument data
   *capture*      creates pzdb, based on file's Zone data
   *escrow*       creates owners map
   *clean*
      processes the dirty instrument list
      deletes empty zrecs based on owners
      repairs owners map
   *adopt*        (adds dispos only, based on owners)
   *smash*        creates smashups based on owners and PreZone data
   *reorg*        invalidates owners by what it does
      deletes Instruments, in effect
      modifies thereby orphaned PreZones to belong to absorbing member Instrument
      repairs owners map afterward
   *match*        (modifies fuzzy data only) 
   *pair*
      creates Action map, based on partners and PreZones
      does not modify PreZones
      adjusts for exotic pairing ahead of smash 2 and perI
   *vet*
      modifies or deletes PreZones based on Action map
   *shrink*       carries out required smashup invalidations 
   *perI*         creates PerInstrument map based on owners and PreZone data

FileWork development ==================================================================================================

> preSampleTaskIf, smellTaskIf, instrumentTaskIf, captureTaskIf, escrowTaskIf, pairTaskIf, vetTaskIf
>                , adoptTaskIf, smashTaskIf, reorgTaskIf, matchTaskIf, cleanTaskIf, perITaskIf
>                , shrinkTaskIf
>                        :: SFFileBoot → ([InstrumentName], [NPInstrumentName]) → FileWork → FileWork
>
> makeFileIterate        :: SFFileBoot → ([InstrumentName], [NPInstrumentName]) → [(Text, FileWork → FileWork)]
> makeFileIterate sffile rost              =
>     [  ("preSample",  preSample)
>      , ("smell",      smell)
>      , ("instrument", instrument)
>      , ("capture",    clean . escrow . capture)
>      , ("smash 1",    smash)
>      , ("reorg",      clean . shrink . reorg) 
>      , ("pair",       pair)
>      , ("vet",        clean . shrink . vet)
>      , ("match",      match)
>      , ("adopt",      adopt)
>      , ("smash 2",    smash)
>      , ("perI",       perI)]
>   where
>     preSample                            = preSampleTaskIf    sffile rost
>     smell                                = smellTaskIf        sffile rost
>     instrument                           = instrumentTaskIf   sffile rost
>     capture                              = captureTaskIf      sffile rost
>     escrow                               = escrowTaskIf       sffile rost
>     clean                                = cleanTaskIf        sffile rost
>     smash                                = smashTaskIf        sffile rost
>     reorg                                = reorgTaskIf        sffile rost
>     match                                = matchTaskIf        sffile rost
>     pair                                 = pairTaskIf         sffile rost
>     vet                                  = vetTaskIf          sffile rost
>     adopt                                = adoptTaskIf        sffile rost
>     shrink                               = shrinkTaskIf       sffile rost
>     perI                                 = perITaskIf         sffile rost

Boot executive function ===============================================================================================
          returns overall PerInstrument map

> surveyInstruments      :: Directives
>                           → ([InstrumentName], [NPInstrumentName])
>                           → VB.Vector SFFileBoot
>                           → IO (VB.Vector SFFileBoot, FileSurvey)
> surveyInstruments dives rost sfs         = do
>   (TIO.putStr . renderTab . printRost fName) rost
>   VB.foldM bootOneFile (VB.empty, defSurvey) sfs
>   where
>     fName                                = "surveyInstruments"
>
>     bootOneFile (vFiles, FileSurvey _ cacheIn matchesIn rdIn) sffile
>                                          = do
>       let fWork                          = foldl' runTaskIf (defFileWork dives) (makeFileIterate sffile rost)
>                                              where runTaskIf fWorkIn (_, fun) = fun fWorkIn             
>       FileSurvey pzdb cacheOut matchesOut rdOut
>                                          ← reduceFileWork fWork
>       let survey                         = FileSurvey
>                                              IntMap.empty
>                                              (Map.union cacheIn cacheOut)
>                                              (combineMatches matchesIn matchesOut)
>                                              (combinerd rdIn rdOut)
>       return (vFiles `VB.snoc` (sffile & (zPreZonesBoot .~ pzdb)), survey)

pre-sample task =======================================================================================================
          open and critique all Sample records in the file

> preSampleTaskIf sffile _ fWork           = fWork & (fwPreSamples .~ preSamplesOut)
>                                                  . (fwRd .~ rdOut)
>   where
>     fName                                = "preSampleTaskIf"
>
>     dives                                = fWork ^. fwDirectives                     
>
>     (preSamplesOut, rdOut)               =
>       let
>         ftuple                           = (fWork ^. fwPreSamples, fWork ^. fwRd)
>         sis            :: [Word]         = (uncurry deriveRange . bounds) (sffile ^. zFileArrays).ssShdrs
>       in
>         foldl' (uncurry sample) ftuple sis
>
>     sample preSamplesIn rdIn si          = (preSamplesIn', rdIn')
>       where
>         preSamplesIn'                    = if dropped ssSample
>                                              then preSamplesIn
>                                              else Map.insert presk ps preSamplesIn
>         rdIn'                            = dispose presk ssSample rdIn
>
>         presk                            = PreSampleKey (sffile ^. zWordFBoot) si
>         ps                               = ChangeName shdr changes name
>         shdr           :: F.Shdr         = (sffile ^. zFileArrays).ssShdrs ! si
>
>         raw                              = shdr.sampleName
>         good                             = fixName raw
>
>         mtype                            = toMaybeSampleType shdr.sampleType
>         stereo         :: Text           =
>           case mtype of
>             Just SampleTypeLeft          → "stereo"
>             Just SampleTypeRight         → "stereo"
>             _                            → "mono"
>
>         sampleSizeOk stS enS             = stS >= 0 && enS - stS >= 32 && enS - stS < 2 ^ (22::Int)
>         goodSampleRate x                 = x == clip (64, 2 ^ (20::Int)) x
>
>         ssSample_
>           | not (goodSampleRate shdr.sampleRate)
>                                          = violated BadSampleRate (T.show shdr.sampleRate)
>           | isNothing mtype              = violated BadSampleType (T.show shdr.sampleType)
>           | not (sampleSizeOk shdr.start shdr.end)
>                                          = violated BadSampleLimits (T.show (shdr.start, shdr.end))
>           | not (goodName raw)           = badButMaybeFix dives.fixBadNames BadName fName raw good
>           | otherwise                    = accepted ToProgram stereo
>
>         (ssSample, changes, name)        = if wasRescued BadName ssSample_
>                                              then (ssSample_, singleton FixBadName, T.pack good)
>                                              else (ssSample_, [],                   T.pack raw)
>
>     violated, accepted :: Impact → Text → [Scan]
>     violated imp clue                    =
>       [Scan Violated imp fName clue]
>     accepted imp clue                    =
>       [Scan Accepted imp fName clue]

smell task ============================================================================================================
          create sample header partner map
          - note: all successful non-linkless PreZone pairings map their L and R to these shdr partners

> smellTaskIf _ _ fWork                    = fWork & ((fwPairing . fwSamplePairings) .~ partnerMap)
>                                                  . (fwRd .~ rdOut)
>   where
>     fName                                = "smellTaskIf"
>
>     partnerMap         :: IntMap Int                   {- [SampleIndex → SampleIndex]            -}
>     (partnerMap, rdOut)                  =
>       let
>         ftuple                           = (IntMap.empty, fWork ^. fwRd)
>         allLeft                          = Map.filter isLeftPS (fWork ^. fwPreSamples)
>       in
>         Map.foldlWithKey (uncurry smell) ftuple allLeft
>
>     smell              :: IntMap Int → ResultDispositions → PreSampleKey → PreSample → (IntMap Int, ResultDispositions)
>     smell m rdFold preskIn pres          =
>       let
>         siIn, siOut    :: Int
>         siIn                             = fromIntegral preskIn.pskwSampleIndex
>         siOut                            = fromIntegral (effPSShdr pres).sampleLink
>         preskOut                         = preskIn{pskwSampleIndex = fromIntegral siOut}
>         mpresOut                         = preskOut `Map.lookup` (fWork ^. fwPreSamples)
>         backOk         :: PreSample → Maybe Bool
>         backOk opres                     =
>           if isRightPS opres && fromIntegral (effPSShdr opres).sampleLink == siIn
>             then Just True
>             else Nothing
>         doPartner             :: Bool    = isJust $ mpresOut >>= backOk
>         ssFrom                           = [Scan Modified Paired fName (T.show siOut)] 
>         ssTo                             = [Scan Modified Paired fName (T.show siIn)] 
>       in
>         if doPartner
>           then (IntMap.insert siIn siOut m, (dispose preskIn ssFrom . dispose preskOut ssTo) rdFold)
>           else (m, rdFold)

instrument task =======================================================================================================
          instantiate InstZoneRecord per Instrument

> instrumentTaskIf sffile _ fWork          = fWork & (fwZRecs .~ zrecsOut)
>                                                  . (fwRd .~ rdOut)
>   where
>     fName                                = "instrumentTaskIf"
>
>     dives                                = fWork ^. fwDirectives                     
>
>     (zrecsOut, rdOut)                    =
>       let
>         ftuple                           = (fWork ^. fwZRecs, fWork ^. fwRd)
>         iis            :: [Word]         = uncurry deriveRange (bounds (sffile ^. zFileArrays).ssInsts)
>       in
>         foldl' (uncurry instInst) ftuple iis
>
>     instInst zrecsIn rdIn wInst
>       | iinst.instBagNdx <= jinst.instBagNdx
>                                          = (zrecsIn', rdIn')
>       | otherwise                        = invokeError "corrupt instBagNdx"
>       where
>         pergm                            = PerGMKey (sffile ^. zWordFBoot) wInst Nothing
>
>         loadInst ii                      = (sffile ^. zFileArrays).ssInsts ! ii
>         iinst                            = loadInst wInst
>         jinst                            = loadInst (wInst + 1)
>
>         raw, good      :: String
>         raw                              = iinst.instName
>         good                             = fixName raw
>
>         zrecsIn'
>           | dropped ssSurvey             = zrecsIn
>           | otherwise                    = LazyI.insert (newZRec ^. zswInst) newZRec zrecsIn
>           where
>             changes                      = if wasRescued BadName ssSurvey then singleton FixBadName else []
>             finalName                    = if wasRescued BadName ssSurvey then good else raw
>             cn                           =
>               ChangeName
>                 iinst
>                 changes
>                 (T.pack finalName)
>             newZRec                      = makeZRec pergm cn
>         rdIn'                            = dispose pergm ssSurvey rdIn
>
>         ssSurvey
>           | iinst.instBagNdx == jinst.instBagNdx
>                                          = violated NoZones (T.show iinst.instName)
>           | not (goodName raw)           = badButMaybeFix dives.fixBadNames BadName fName raw good
>           | otherwise                    = accepted ToProgram (T.show pergm.pgkwInst)
>
>     violated imp clue                    =
>       [Scan Violated imp fName clue]
>     accepted imp clue                    =
>       [Scan Accepted imp fName clue]

capture task ==========================================================================================================
          populate zrecs with PreZones

> captureTaskIf sffile _ fWork             = fWork & (fwZRecs .~ zrecsOut)
>                                                  . (fwPreZones .~ pzdbOut)
>                                                  . (fwRd .~ rdOut)
>   where
>     uName                                = "captureTaskIf"
>
>     dives                                = fWork ^. fwDirectives
>     sw                                   = dives.synthSwitches
>
>     (zrecsOut, pzdbOut, _, rdOut)        =
>       let
>         ftuple                           = (fWork ^. fwZRecs, fWork ^. fwPreZones, defZone, fWork ^. fwRd)
>       in
>         LazyI.foldl' capture ftuple (fWork ^. fwZRecs)
>
>     ibags                                = (sffile ^. zFileArrays).ssIBags
>     igens                                = (sffile ^. zFileArrays).ssIGens
>     iinsts                               = (sffile ^. zFileArrays).ssInsts
>     imods                                = (sffile ^. zFileArrays).ssIMods
>

Handle capture for one instrument =====================================================================================

>     capture (zrecsIn, pzdbIn, _, rdIn) zrec
>                                          = (zrecsIn', pzdbIn', defZone, rdIn')
>       where
>         pergm                            = instKey zrec
>         rdMain                           = dispose (instKey zrec) ss rdIn
>         iName                            = (zrec ^. zswChanges).cnName
>
>         (zrecsIn', ss)                   =
>           if any (isLeft . snd) judged
>             then (zrecsIn,                                   ssCaptured iName)
>             else (LazyI.delete (zrec ^. zswInst) zrecsIn,    ssBadZones)

produce and process judgements per zone ===============================================================================

>         judged         :: [(Word, Either PreZone (PreZoneKey, [Scan]))]
>         judged                           =
>           let
>             ibagi                        = F.instBagNdx (iinsts ! pgkwInst pergm)
>             jbagi                        = F.instBagNdx (iinsts ! (pgkwInst pergm + 1))
>             judge bix                    = (bix, judgePreZone pergm bix)
>           in
>             map judge (deriveRange ibagi jbagi)
>
>         (_, pzdbIn', _, rdIn')           = foldl' acceptZone (zrecsIn', pzdbIn, defZone, rdMain) judged
>           where
>             acceptZone (_, pzdbIn, sfzoneIn, rdIn) (bix, eor)
>                                          = either doNormal doError eor
>               where
>                 doNormal pz              =
>                   let
>                     bz                   = buildZone sfzoneIn (Just pz) bix
>                     pzdbIn'              = LazyI.insert (wordB pz) pz{pzSFZone = bz} pzdbIn
>                   in
>                     (zrecsIn', pzdbIn', sfzoneIn, rdIn) 
>
>                 doError (k, ssZone)      =
>                   let
>                     bz                   = buildZone defZone Nothing bix
>                   in
>                     if hasImpact GlobalZone ssZone
>                       then (zrecsIn'   , pzdbIn   , bz         , rdIn)
>                       else (zrecsIn'   , pzdbIn   , sfzoneIn   , dispose k ssZone rdIn)
>
>     judgePreZone       :: PerGMKey → Word → Either PreZone (PreZoneKey, [Scan])
>     judgePreZone pergm bix
>       | isNothing digest.zdSampleIndex   = Right (prezk, ssGlobalZone)
>       | isNothing mpres                  = Right (prezk, ssOrphaned)
>       | not (okGMRanges digest)          = Right (prezk, ssBadGMRange      (rangeClue pz))
>       | hasRom pz                        = Right (prezk, ssRom             (romClue pz))
>       | isJust probeLimits               = Right (prezk, ssApplied         (fromJust probeLimits))
>       | otherwise                        = Left pz{pzChanges = ChangeEar (effPSShdr pres) []}
>       where
>         fName                            = "judgePreZone"
>
>         gens           :: [F.Generator]
>         gens                             =
>           let
>             (xgeni, ygeni)               = (F.genNdx $ ibags ! bix, F.genNdx $ ibags ! (bix + 1))
>           in
>             profess
>               (0 <= xgeni && xgeni <= ygeni)
>               (T.unwords [fName, "SoundFont file corrupt (gens)"])
>               (map (igens !) (deriveRange xgeni ygeni))
>             
>         digest                           = formDigest gens                                 
>         pz                               = makePreZone (sffile ^. zWordFBoot) pergm.pgkwInst bix digest pres.cnSource
>
>         prezk                            = extractZoneKey pz
>         mpres                            = extractSampleKey pz `Map.lookup` (fWork ^. fwPreSamples)
>         pres                             = deJust "pres" mpres
>
>         probeLimits                      =
>           if ok
>             then Nothing
>             else Just $ T.unwords [sh stA, sh enA, sh stL, sh enL, T.show digest.zdSampleMode]
>           where
>             shdr                         = effPZShdr pz
>             sh         :: Word → Text
>             sh w                         = T.pack $ showHex w []
>
>             stA                          = shdr.start     + fromIntegral digest.zdStart
>             enA                          = shdr.end       + fromIntegral digest.zdEnd
>             stL                          = shdr.startLoop + fromIntegral digest.zdStartLoop
>             enL                          = shdr.endLoop   + fromIntegral digest.zdEndLoop
>
>             ok                           =
>               0 <= stA && stA <= enA && 0 <= stL && stL <= enL
>               && enA - stA < 2 ^ (22::Word)
>               && (digest.zdSampleMode == Just A.NoLoop || enL - stL < 2 ^ (22::Word))

consume zone ==========================================================================================================

>     buildZone          :: SFZone → Maybe PreZone → Word → SFZone
>     buildZone fromZone mpz bix
>       | traceIf trace_BZ False           = undefined
>       | otherwise                        = foldr (uncurry addMod) (foldl' addGen fromZone gens) mods
>       where
>         fName                            = "buildZone"
>         trace_BZ                         =
>           T.unwords [fName, T.show (sffile ^. zWordFBoot, bix), zName, T.show (fromZone == defZone)]
>
>         zName                            =
>           case mpz of
>             Nothing                      → "<global>"
>             Just pz                      → T.show (effPZShdr pz).sampleName
>
>         gens           :: [F.Generator]  =
>           profess
>             (xgeni <= ygeni)
>             (T.unwords[fName, "SoundFont file", T.show (sffile ^. zWordFBoot), sffile ^. zFilename, "corrupt gens"])
>             (map (igens !) (deriveRange xgeni ygeni))
>           where
>             xgeni                        = F.genNdx $ ibags ! bix
>             ygeni                        = F.genNdx $ ibags ! (bix + 1)
>         mods           :: [(Node, F.Mod)]
>         mods                             =
>           profess
>             (xmodi <= ymodi)
>             (T.unwords[fName, "SoundFont file", T.show (sffile ^. zWordFBoot), sffile ^. zFilename, "corrupt mods"])
>             (zip [baseId..] (map (imods !) (deriveRange xmodi ymodi)))
>           where
>             xmodi                        = F.modNdx $ ibags ! bix
>             ymodi                        = F.modNdx $ ibags ! (bix + 1)
>             baseId     :: Node           = if fromZone == defZone then 10_000 else 20_000
>
>     addGen             :: SFZone → F.Generator → SFZone
>     addGen iz gen =
>       case gen of
>       F.InstIndex w                      → iz {zInstIndex =                Just w}
>       F.Key w                            → iz {zKey =                      tmclip w}
>       F.Vel w                            → iz {zVel =                      tnclip w}
>       F.InitAtten i                      → iz {zInitAtten =                tdclip i}
>       F.CoarseTune i                     → iz {zCoarseTune =               t1clip i}
>       F.FineTune i                       → iz {zFineTune =                 t2clip i}
>       F.SampleIndex w                    → iz {zSampleIndex =              Just w}
>       F.SampleMode m                     → iz {zSampleMode =               Just m}
>       F.ScaleTuning i                    → iz {zScaleTuning =              t3clip i}
>       F.ExclusiveClass i                 → iz {zExclusiveClass =           (tnclip . fromIntegral) i}
>
>       F.DelayVolEnv i                    → iz {zDelayVolEnv =              tcclip i}
>       F.AttackVolEnv i                   → iz {zAttackVolEnv =             tcclip i}
>       F.HoldVolEnv i                     → iz {zHoldVolEnv =               tcclip i}
>       F.DecayVolEnv i                    → iz {zDecayVolEnv =              tcclip i}
>       F.SustainVolEnv i                  → iz {zSustainVolEnv =            tdclip i}
>       F.ReleaseVolEnv i                  → iz {zReleaseVolEnv =            tbclip i}
>
>       F.Chorus i                         → iz {zChorus =                   ticlip i}
>       F.Reverb i                         → iz {zReverb =                   ticlip i}
>       F.Pan i                            → iz {zPan =                      tpclip i}
>
>       F.RootKey w                        → iz {zRootKey =                  tmclip w}
>
>       F.ModLfoToPitch i                  → iz {zModLfoToPitch =            teclip i}
>       F.VibLfoToPitch i                  → iz {zVibLfoToPitch =            teclip i}
>       F.ModEnvToPitch i                  → iz {zModEnvToPitch =            teclip i}
>       F.InitFc i                         → iz {zInitFc =                   tfclip i}
>       F.InitQ i                          → iz {zInitQ =                    tqclip i}
>       F.ModLfoToFc i                     → iz {zModLfoToFc =               teclip i}
>       F.ModEnvToFc i                     → iz {zModEnvToFc =               teclip i}
>       F.ModLfoToVol i                    → iz {zModLfoToVol =              tvclip i}
>       F.DelayModLfo i                    → iz {zDelayModLfo =              tcclip i}
>       F.FreqModLfo i                     → iz {zFreqModLfo =               taclip i}
>       F.DelayVibLfo i                    → iz {zDelayVibLfo =              tcclip i}
>       F.FreqVibLfo i                     → iz {zFreqVibLfo =               taclip i}
>       F.DelayModEnv i                    → iz {zDelayModEnv =              tcclip i}
>       F.AttackModEnv i                   → iz {zAttackModEnv =             tbclip i}
>       F.HoldModEnv i                     → iz {zHoldModEnv =               tcclip i}
>       F.DecayModEnv i                    → iz {zDecayModEnv =              tbclip i}
>       F.SustainModEnv i                  → iz {zSustainModEnv =            ticlip i}
>       F.ReleaseModEnv i                  → iz {zReleaseModEnv =            tbclip i}
>       F.KeyToModEnvHold i                → iz {zKeyToModEnvHold =          tkclip i}
>       F.KeyToModEnvDecay i               → iz {zKeyToModEnvDecay =         tkclip i}
>       F.KeyToVolEnvHold i                → iz {zKeyToVolEnvHold =          tkclip i}
>       F.KeyToVolEnvDecay i               → iz {zKeyToVolEnvDecay =         tkclip i}
>       _                                  → iz
>
>     addMod             :: Node → F.Mod → SFZone → SFZone
>     addMod mId fmod sfzone               = maybe sfzone hookIn mm8r
>       where
>         hookIn m8r                       = sfzone{zModulators = m8r : sfzone.zModulators}
>
>         modSrc_                          = unpackModSrc fmod.srcOper
>         amtSrc_                          = unpackModSrc fmod.amtSrcOper
>         modSrc                           = fromJust modSrc_
>         amtSrc                           = fromJust amtSrc_
>
>         mm8r
>           | not sw.useModulators         = Nothing
>           | isNothing modSrc_ || isNothing amtSrc_
>                                          = Nothing
>           | otherwise                    =
>             Just defModulator{mrModId = mId}
>               >>= addAmtSrc                amtSrc
>               >>= addSrc                   modSrc
>               >>= addDest                  fmod.destOper
>               >>= addAmount                (fromIntegral fmod.amount)
>
>     ssTempl8 dispo imp clue              = [Scan dispo imp uName clue]
>     ssCaptured                           = ssTempl8 Modified   Captured
>     ssBadZones                           = ssTempl8 Violated   BadZones     "see PreZone dispositions"
>     ssGlobalZone                         = ssTempl8 Accepted   GlobalZone   noClue
>     ssOrphaned                           = ssTempl8 Dropped    Orphaned     noClue
>     ssBadGMRange                         = ssTempl8 Violated   BadGMRange
>     ssRom                                = ssTempl8 Violated   RomBased
>     ssApplied                            = ssTempl8 Violated   BadAppliedLimits
>
>     stype pz                             = F.sampleType (effPZShdr pz)
>     hasRom pz                            = stype pz >= 0x8000
>     romClue pz                           = T.pack $ showHex (stype pz) []
>     rangeClue pz                         = T.show (pz.pzDigest.zdKeyRange, pz.pzDigest.zdVelRange)

escrow task ===========================================================================================================
          after capturing PreZones and all that, build the owners map

> escrowTaskIf _ _ fWork                   = fWork & (fwZoneOwners .~ makeOwners (fWork ^. fwPreZones))

convenience functions =================================================================================================
          unpair           - cram all Ls and Rs from partner map into single set
          makeActions      - turn input set of bixen into instrument-to-zones "actions list"
          makeOwners       - generate owners map from raw PreZones
          repairOwners     - fix owners map after modifying zones

> unpair                 :: IntMap Int                   {- [BagIndex → BagIndex]                  -}
>                           → IntSet                     {- [BagIndex]                             -}
> unpair                                   =
>   let
>     consume iset ifrom ito               = (IntSet.insert ito . IntSet.insert ifrom) iset
>   in
>     IntMap.foldlWithKey consume IntSet.empty
>
> makeActions            :: LazyI PreZone                {- [BagIndex → pz]                        -}
>                           → IntSet                     {- [BagIndex]                             -}
>                           → IntMap IntSet              {- [InstIndex → [BagIndex]]               -}
> makeActions pzdb                         = IntSet.foldl' build IntMap.empty
>   where
>     build actions bix                    =
>       IntMap.insertWith IntSet.union (wordI pz) (IntSet.singleton bix) actions
>                                              where pz = pzdb LazyI.! bix
>
> makeOwners             :: LazyI PreZone                {- [BagIndex → pz]                       -}
>                           → IntMap IntSet              {- [InstIndex → [BagIndex]]              -}
> makeOwners                               = LazyI.foldl' build IntMap.empty
>   where
>     build pzdb pz                        =
>       IntMap.insertWith IntSet.union (wordI pz) (IntSet.singleton (wordB pz)) pzdb
>
> repairOwners           :: LazyI PreZone                {- [BagIndex → pz]                        -}
>                           → IntSet                     {- [InstIndex]                            -}
>                           → IntMap IntSet              {- [InstIndex → [BagIndex]]               -}
>                           → IntMap IntSet              {- [InstIndex → [BagIndex]]               -}
> repairOwners pzdb dirtyIs owners         = culled `IntMap.union` makeOwners (LazyI.filter wasDirty pzdb) 
>   where
>     culled                               = IntSet.foldl' (flip IntMap.delete) owners dirtyIs
>     wasDirty pz                          = wordI pz `IntSet.member` dirtyIs

pair task =============================================================================================================
          store (1) reject action map (dirty zs), (2) dispo (3) dirty is (4) crossers, to be used later on

> pairTaskIf _ _ fWork                     = fWork & (fwPairing . fwDirtyZs .~ dirtyZs)
>                                                  . (fwRd .~ (syFinal ^. psDispos))
>                                                  . (fwDirtyIs .~ dirtyIs)
>                                                  . (fwZoneCrossing .~ crossers)
>   where
>     fName                                = "pairTaskIf"
>
>     dives                                = fWork ^. fwDirectives           
>     pzdb                                 = fWork ^. fwPreZones

pairing main loop  ====================================================================================================
          After somehow generating the pair list for this sffile, reject all other stereo zones - they failed to pair!
          The "somehow" is to make pairs if and only if L and R's zones fall into identical "pair slots".

>     syFinal            :: PairsSurvey    = head $ dropWhile unfinished $ iterate nextGen sinit
>       where
>         sinit                            =
>           PairsSurvey 
>             (LazyI.keysSet $ LazyI.filter isStereoPZ pzdb) 
>             IntMap.empty
>             (fWork ^. fwRd)
>             [("nominal", nominal), ("exotic", exotic), ("linkless", linkless)]
>         unfinished sy                    = (not . IntSet.null) (sy ^. psUnpaired) && (not . null) sy.psTasks
>         nextGen sy                       =
>           let
>             phaseTag                     = (fst . head) sy.psTasks
>             newPairs                     = (snd . head) sy.psTasks sy
>             dispos'                      = IntMap.foldlWithKey' announce (sy ^. psDispos) newPairs
>             announce rdFold ifrom ito    = (dispose pzkFrom ssFrom . dispose pzkTo ssTo) rdFold
>               where
>                 pzkFrom                  = extractZoneKey $ pzdb LazyI.! ifrom
>                 pzkTo                    = extractZoneKey $ pzdb LazyI.! ito
>                 cluey n                  = T.unwords [phaseTag, T.show n]
>                 ssFrom                   = [Scan Modified Paired fName (cluey ito)] 
>                 ssTo                     = [Scan Modified Paired fName (cluey ifrom)] 
>           in
>             PairsSurvey
>               ((sy ^. psUnpaired) `IntSet.difference` unpair newPairs)
>               ((sy ^. psPaired) `IntMap.union` newPairs)
>               dispos'
>               (tail sy.psTasks)

Pairing algorithm phases ==============================================================================================
      Each of these three functions operates on unpaired set. They are invoked, in sequence, during iterate.

>     nominal, exotic, linkless
>                        :: PairsSurvey → IntMap Int
>     nominal sy                            =
>       IntMap.foldlWithKey (conduce False (sy ^. psUnpaired)) IntMap.empty (fWork ^. (fwPairing . fwSamplePairings))
>     exotic sy                             =
>       IntMap.foldlWithKey (conduce  True (sy ^. psUnpaired)) IntMap.empty (fWork ^. (fwPairing . fwSamplePairings))
>     linkless sy                           =
>       let
>         (bixenL, bixenR)                  = IntSet.partition isLeft (sy ^. psUnpaired)
>                                               where isLeft bix = isLeftPZ $ pzdb LazyI.! bix 
>       in
>         if dives.linklessPairing
>           then inducePairs False bixenL bixenR
>           else IntMap.empty

Form the maps from Left or Right (SampleIndex) to one or more BagIndex

>     mLeft, mRight      :: IntMap IntSet                {- [SampleIndex → [BagIndex]]             -}
>     (mLeft, mRight)                      =
>       LazyI.foldl' (uncurry form) (IntMap.empty, IntMap.empty) pzdb
>       where
>         form mleft mright pz
>           | isLeftPZ pz                  = (putMembers pz mleft, mright)
>           | isRightPZ pz                 = (mleft, putMembers pz mright)
>           | otherwise                    = (mleft, mright)
>         putMembers pz                    =
>           IntMap.insertWith IntSet.union (wordS pz) (IntSet.singleton $ wordB pz)
>
>     conduce            :: Bool                         {- exotic                                 -}
>                           → IntSet                     {- [BagIndex]                             -}
>                           → IntMap Int                 {- [BagIndex → BagIndex]                  -}
>                           → Int                        {- SampleIndex                            -}
>                           → Int                        {- SampleIndex                            -}
>                           → IntMap Int                 {- [BagIndex → BagIndex]                  -}
>     conduce exo unp soFar siFrom siTo    = soFar `IntMap.union` inducePairs exo bsL bsR
>       where
>         bsL, bsR       :: IntSet                       {- [BagIndex]                             -}             
>         bsL                              =
>           maybe IntSet.empty (unp `IntSet.intersection`) (siFrom `IntMap.lookup` mLeft)
>         bsR                              =
>           maybe IntSet.empty (unp `IntSet.intersection`) (siTo `IntMap.lookup` mRight)

Induce Pairs ==========================================================================================================
      Peg 'em and pin 'em! I.E. collate (peg) candidates to push (pin) matchers to pairs list.

>     inducePairs        :: Bool                         {- exotic                                 -}
>                           → IntSet                     {- [BagIndex]                             -}
>                           → IntSet                     {- [BagIndex]                             -}
>                           → IntMap Int                 {- [BagIndex → BagIndex]                  -}
>     inducePairs exo bixenL bixenR        = Map.foldlWithKey ((pin . peg) bixenR) IntMap.empty (peg bixenL) 
>       where
>         allowCross                       = exo && dives.crossInstrumentPairing
>         allowParallel                    = exo && dives.parallelPairing
>
>         peg            :: IntSet                       {- [BagIndex]                             -}
>                           → Map PairingSlot IntSet     {- [ps → [BagIndex]]                      -}
>         peg                              = IntSet.foldl' pegBix Map.empty
>           where
>             pegBix islots bix            = 
>               let
>                 pz                       = pzdb LazyI.! bix
>                 iSlot                    = PairingSlot
>                                              (if allowCross || allowParallel then Nothing else Just pz.pzWordI)
>                                              (fromMaybe (0, qMidiWord128 - 1) pz.pzDigest.zdKeyRange)
>                                              (fromMaybe (0, qMidiWord128 - 1) pz.pzDigest.zdVelRange)
>               in
>                 Map.insertWith IntSet.union iSlot (IntSet.singleton bix) islots
>
>         pin            :: Map PairingSlot IntSet       {- [ps → [BagIndex]]                      -}
>                           → IntMap Int                 {- [BagIndex → BagIndex]                  -}
>                           → PairingSlot                {- ps                                     -}
>                           → IntSet                     {- [BagIndex]                             -}
>                           → IntMap Int                 {- [BagIndex → BagIndex]                  -}
>         pin pegBoard oldPairs iSlot bL   = oldPairs `IntMap.union` IntMap.fromList newPairs
>           where
>             bR                           = Map.lookup iSlot pegBoard
>             zipped                       = zip (IntSet.toList bL) (maybe [] IntSet.toList bR)
>             newPairs
>               | null zipped              = []
>               | not allowParallel && not allowCross && length zipped == 1
>                                          = zipped
>               | otherwise                =
>                 (if allowParallel then zipParallel else []) ++ (if allowCross then zipCross else [])
>
>             (zipParallel, zipCross)      = partition (uncurry areParallel) zipped
>               where
>                 areParallel bixL bixR    =    (pzdb LazyI.! bixL).pzWordI
>                                            == (pzdb LazyI.! bixR).pzWordI   

Pairing book-keeping ==================================================================================================
          identify crossers from among all pairs by filtering zone pairs that do not share an instrument owner

>     dirtyZs                              = makeActions pzdb (syFinal ^. psUnpaired)
>     dirtyIs                              = IntMap.keysSet dirtyZs `IntSet.union` IntMap.keysSet crossers
>     crossers                             =
>       let
>         marry m bixL bixR
>           | instL == instR               = m
>           | otherwise                    = include instL bixL (include instR bixR m)
>           where
>             include k v                  = IntMap.insertWith IntSet.union k (IntSet.singleton v)
>
>             (instL, instR)               = (wordI (pzdb LazyI.! bixL), wordI (pzdb LazyI.! bixR))
>       in
>         IntMap.foldlWithKey marry IntMap.empty (syFinal ^. psPaired)  

vet task ==============================================================================================================
          switch bad stereo zones to mono, or off altogether (modifies pzdb)

> vetTaskIf _ _ fWork                      = fWork & (fwPreZones .~ pzdbOut)
>                                                  . (fwRd .~ rdOut)
>                                                  . (fwPairing . fwDirtyZs .~ IntMap.empty)
>   where
>     dives                                = fWork ^. fwDirectives                     
>
>     (pzdbOut, rdOut)                     =
>       let
>         ftuple                           = (fWork ^. fwPreZones, fWork ^. fwRd)
>       in
>         LazyI.foldl' vetter ftuple (fWork ^. fwZRecs)
>
>     vetter vetIn zrec                    =
>       let
>         mbixen                           = (zrec ^. zswInst) `IntMap.lookup` (fWork ^. (fwPairing . fwDirtyZs))
>       in
>         maybe vetIn (uncurry vetActions vetIn zrec) mbixen
>
>     vetActions pzdbIn rdIn zrec          = IntSet.foldl' (uncurry actionFun) (pzdbIn, rdIn)
>       where
>         fName                            = "vetActions"
>
>         actionFun                        = if dives.switchBadStereoZonesToMono 
>                                              then makeThemMono
>                                              else killThem
>         makeThemMono, killThem, actionFun
>                        :: LazyI PreZone
>                           → ResultDispositions
>                           → Int
>                           → (LazyI PreZone, ResultDispositions)
>         makeThemMono pzdb rd bix         =
>           let
>             pz                           = pzdb LazyI.! bix
>           in
>             (LazyI.update (Just . makeMono) (wordB pz) pzdb, rd)        
>         killThem pzdb rd bix             = 
>           let
>             pz                           = pzdb LazyI.! bix
>             ssKill                       =
>               [Scan Violated BadStereoPartner fName (zrec ^. zswChanges).cnName]
>           in
>             (LazyI.update (const Nothing) (wordB pz) pzdb, dispose (extractZoneKey pz) ssKill rd)

adopt task ============================================================================================================
          mark adoption

> adoptTaskIf _ _ fWork                    = fWork & (fwZRecs .~ zrecsOut)
>                                                  . (fwRd .~ rdOut)
>   where
>     fName                                = "adoptTaskIf"
>
>     (zrecsOut, rdOut)                    =
>       let
>         ftuple                           = (fWork ^. fwZRecs, fWork ^. fwRd)
>       in
>         LazyI.foldl' adopter ftuple (fWork ^. fwZRecs)
>
>     adopter (zrecsIn, rdIn) zrec         =
>       case (zrec ^. zswInst) `IntMap.lookup` (fWork ^. fwZoneOwners) of
>         Nothing                          → (LazyI.delete (zrec ^. zswInst) zrecsIn, rdIn)
>         Just iset                        → (zrecsIn, IntSet.foldl' (adopt zrec) rdIn iset)
>
>     adopt zrec rdFold bix                =
>       let
>         pz                               = (fWork ^. fwPreZones) LazyI.! bix
>         imp                              = if wasSwitchedToMono pz then AdoptedAsMono else Adopted
>         ssAdopt                          =
>           [Scan Modified imp fName (zrec ^. zswChanges).cnName]
>       in
>         dispose (extractSampleKey pz) ssAdopt rdFold

smash task ============================================================================================================
          Lazy-compute smashups for each instrument.
          Initiated multiple times, only Lazy-computes the zrec's smashup if it currently contains Nothing.

> smashTaskIf _ _ fWork                    = fWork & (fwZRecs %~ LazyI.map smasher)
>   where
>     smasher zrec                         =
>       let
>         tag                              = T.show (zrec ^. zswInst)
>
>         bixenOwned                       =
>           fromMaybe IntSet.empty ((zrec ^. zswInst) `IntMap.lookup` (fWork ^. fwZoneOwners))
>         bixenCrossing                    =
>           fromMaybe IntSet.empty ((zrec ^. zswInst) `IntMap.lookup` (fWork ^. fwZoneCrossing))
>
>         smashVar                         =
>           (zrec ^. zsSmashup)
>             <|> Just (computeInstSmashup tag (fWork ^. fwPreZones) (bixenOwned `IntSet.union` bixenCrossing))
>       in
>         zrec & (zsSmashup .~ smashVar)
>
> computeInstSmashup     :: Text → LazyI PreZone → IntSet → Smashing Word
> computeInstSmashup tag pzdb bixen
>   | traceNot trace_CIS False             = undefined
>   | otherwise                            =
>   profess
>     (not (LazyI.null pzdb) && not (IntSet.null bixen))
>     (T.unwords [fName, tag, "no zones"])
>     (smashSubspaces tag [qMidiWord128, qMidiWord128, 2] (LazyI.map extractSpace pzs))
>   where
>     fName                                = "computeInstSmashup"
>     trace_CIS                            = T.unwords [fName, tag, T.show (LazyI.keys pzs)]
>
>     pzs                :: LazyI PreZone  = accessPreZones fName pzdb bixen

reorg task ============================================================================================================
          where appropriate, make one instrument out of many

Overview: the member instruments of a qualified group will be absorbed into the lead (member). She takes all of their 
zones, in effect. The mapping (member → lead) :: (Word → Word) is the absorption map.

To build the map
 1. collect all instrument names

 2. group by similar strings

 3. drop the strings, retaining member → lead structure

 4. filter any proposed absorptions via #5 qualify

 5. implement a suitability calculation 

> reorgTaskIf _ _ fWork                    =
>   if not dives.doAbsorption
>     then fWork
>     else fWork & (fwZRecs .~ zrecsOut)
>                . (fwPreZones .~ rebased)
>                . (fwDirtyIs .~ IntMap.keysSet absorptionMap)
>                . (fwRd .~ rdOut)
>   where
>     dives                                = fWork ^. fwDirectives
>     pzdb                                 = fWork ^. fwPreZones
>
>     closeEnough x y                      = dives.absorbThreshold < howClose (fst x) (fst y)
>     howClose txt0 txt1                   = maybe 0 measure mquery
>       where
>         mquery                           = T.commonPrefixes txt0 txt1
>         measure        :: (Text, Text, Text) → Rational
>         measure (common, _, _)           = fromIntegral (T.length common) % fromIntegral (T.length txt1)
>
>     (zrecsOut, rdOut)                    =
>       let
>         ftuple                           = (fWork ^. fwZRecs, fWork ^. fwRd)
>       in
>         LazyI.foldl' (uncurry reorger) ftuple (fWork ^. fwZRecs)
>
>     reorger zrecs rdFold zrec
>       | rprobe                           = (zrecs,                                 dispose pergm scansRej rdFold)
>       | isNothing aprobe                 = (zrecs,                                 rdFold)
>       | party == (zrec ^. zswInst)       = (zrecs,                                 dispose pergm scansIng rdFold)
>       | otherwise                        = (LazyI.delete (zrec ^. zswInst) zrecs,  dispose pergm scansEd rdFold)
>       where
>         fName                            = "reorger"
>
>         pergm                            = instKey zrec
>
>         rprobe                           = (zrec ^. zswInst) `IntSet.member` rejected
>         aprobe                           = (zrec ^. zswInst) `IntMap.lookup` absorptionMap
>
>         party                            = deJust "aprobe" aprobe
>
>         ssTempl8 dispo imp clue          = [Scan dispo imp fName clue]
>         scansIng                         = ssTempl8 Modified   Absorbing    noClue
>         scansEd                          = ssTempl8 Dropped    Absorbed     (T.show party)
>         scansRej                         = ssTempl8 NoChange   NoAbsorption noClue
>
>     unvetted, ready, nogood
>                        :: IntMap IntSet                {- [InstIndex → [InstIndex]]              -}
>
>     unvetted                             = foldr (IntMap.union . rewire) IntMap.empty groups
>       where
>         groups                           = filter noSingletons (groupBy closeEnough instNames)
>                                              where noSingletons x = 1 < length x
>         instNames                        = LazyI.foldl' extract [] (fWork ^. fwZRecs)
>                                              where extract ns zrec = ((zrec ^. zswChanges).cnName, zrec ^. zswInst) : ns
>         rewire ns                        =
>           IntMap.insert ((snd . head) ns) (IntSet.fromList (map snd ns)) IntMap.empty
>
>     (ready, nogood)                      = IntMap.partitionWithKey qualify unvetted
>       where
>         qualify        :: Int → IntSet → Bool
>         qualify leadI memberIs
>           | null smashups                = error "null smashups?!?"
>           | 0 == osmashup.smashStats.countMultiples
>                                          = True
>           | membersHaveVR memberIs       = True
>           | otherwise                    = False
>           where
>             zrecSmash  :: Int → Smashing Word
>             zrecSmash inst               = fromJust (((fWork ^. fwZRecs) LazyI.! inst) ^. zsSmashup)
>             smashups                     = map zrecSmash (IntSet.toList memberIs)
>             osmashup                     = (foldl' smashSmashings (head smashups) (tail smashups))
>                                              {smashTag = T.unwords [T.show (leadI, memberIs)]}
>         -- VR = Velocity Range(s)
>         membersHaveVR iset               = all zonesHaveVR (IntSet.toList iset)
>         zonesHaveVR inst                 = any zoneHasVR (IntSet.toList bixen)
>                                              where bixen = (fWork ^. fwZoneOwners) IntMap.! inst
>         zoneHasVR bix                    = 
>           let
>             pz                           = (fWork ^. fwPreZones) LazyI.! bix
>           in
>             case pz.pzDigest.zdVelRange of
>               Just rng                   → rng /= (0, qMidiWord128 - 1)
>               Nothing                    → False
>
>     rejected           :: IntSet                       {- [InstIndex]                            -}
>     rejected                             = IntMap.foldr IntSet.union IntSet.empty nogood
>
>     absorptionMap      :: IntMap Int                   {- [InstIndex → InstIndex]                -}
>     absorptionMap                        = IntMap.foldlWithKey fold1Fun IntMap.empty ready
>       where
>         fold1Fun qIn wLead               =
>           let
>             fold2Fun qFold wMember       = IntMap.insert wMember wLead qFold
>           in
>             IntSet.foldl' fold2Fun qIn
>
>     rebased            :: LazyI PreZone                {- [BagIndex → pz]                        -}
>     rebased                              = LazyI.foldlWithKey rebase pzdb pzdb
>       where
>         rebase pzdb k pz                 =
>           let
>             bang leadI                   = LazyI.update change k pzdb
>                                              where change _ = Just pz{pzWordI = fromIntegral leadI}
>           in
>             maybe pzdb bang (IntMap.lookup (wordI pz) absorptionMap)

match task ============================================================================================================
          accumulate all fuzzy matches

> matchTaskIf _ _ fWork                    = fWork & fwMatches .~ Matches sMatches iMatches
>   where
>     dives                                = fWork ^. fwDirectives
>     procon                               = dives.proConRatio
>     narrow                               = dives.narrowRosterForBoot
>
>     sMatches                             =
>       let
>         computeFF m k v                  = Lazy.insert k (computem v) m
>         computem v                       = computeFFMatches procon v.cnName narrow
>       in
>         Map.foldlWithKey computeFF Lazy.empty (fWork ^. fwPreSamples)
>
>     iMatches                             =
>       let
>         computeFF m zrec                 = Lazy.insert (instKey zrec) (computem zrec) m
>         computem zrec                    = computeFFMatches procon (zrec ^. zswChanges).cnName narrow
>       in
>         LazyI.foldl' computeFF Lazy.empty (fWork ^. fwZRecs)    

shrink task ===========================================================================================================
          Accounts for pairing activity-caused invalidations; when instrument includes unowned zones, below
          invalidates smashups to be lazily recalculated (in later pass).

> shrinkTaskIf _ _ fWork                   = fWork & fwZRecs %~ LazyI.map shrinker
>   where
>     shrinker zrec                        = if (zrec ^. zswInst) `IntSet.member` (fWork ^. fwDirtyIs)
>                                              then zrec & (zsSmashup .~ Nothing)
>                                              else zrec

clean task ============================================================================================================
          1. repair owners
          2. remove zrecs that have gone bad

> cleanTaskIf _ _ fWork                    = fWork & (fwZRecs .~ zrecsOut)
>                                                  . (fwDirtyIs .~ IntSet.empty)
>                                                  . (fwRd .~ rdOut)
>                                                  . (fwZoneOwners .~ ownersOut)
>   where
>     fName                                = "cleanTaskIf"
>
>     ownersOut          :: IntMap IntSet  =
>       repairOwners (fWork ^. fwPreZones) (fWork ^. fwDirtyIs) (fWork ^. fwZoneOwners)
>
>     (zrecsOut, rdOut)                    =
>       let
>         ftuple                           = (fWork ^. fwZRecs, fWork ^. fwRd)
>       in
>         LazyI.foldl' cleaner ftuple (fWork ^. fwZRecs)
>
>     cleaner (zrecs, rdFold) zrec         =
>       let
>         ssNoZones                        = [Scan Dropped NoZones fName noClue]
>       in
>         if (zrec ^. zswInst) `IntMap.member` ownersOut
>           then (zrecs, rdFold)
>           else (LazyI.delete (zrec ^. zswInst) zrecs, dispose (instKey zrec) ssNoZones rdFold)

perI task =============================================================================================================
          generating PerInstrument map

> perITaskIf _ _ fWork                     = fWork & (fwPerInstruments .~ perIs)
>                                                  . (fwRd .~ rdOut)
>   where
>     fName              :: Text           = "perITaskIf"
>
>     (perIs, rdOut)                       =
>       LazyI.foldl' (uncurry makePerI) (Map.empty, fWork ^. fwRd) (fWork ^. fwZRecs)   
>
>     makePerI m rdFold zrec               = (Map.insert pergm perI m, dispose pergm ssInstrument rdFold')
>       where
>         pergm          :: PerGMKey       = instKey zrec
>
>         owned                            =
>           fromMaybe IntSet.empty ((zrec ^. zswInst) `IntMap.lookup` (fWork ^. fwZoneOwners))
>         crossing                         =
>           fromMaybe IntSet.empty ((zrec ^. zswInst) `IntMap.lookup` (fWork ^. fwZoneCrossing))
>         perI                             = 
>           PerInstrument 
>             (zrec ^. zswChanges)
>             owned
>             crossing
>             (deJust fName (zrec ^. zsSmashup))
>
>         ssInstrument                     =
>           [Scan Accepted ToCache fName 
>              (T.show (IntSet.size owned, IntSet.size crossing))]
>         ssPreZone                        =
>           [Scan Accepted ToCache fName (T.show (zrec ^. zswInst))]
>
>         rdFold'                          =
>           let
>             blessZone rd bix             = dispose (extractZoneKey pz) ssPreZone rd
>                                              where pz = (fWork ^. fwPreZones) LazyI.! bix
>           in
>             IntSet.foldl' blessZone rdFold (allBixen perI)

The End