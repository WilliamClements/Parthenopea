> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE OverloadedRecordDot #-}
> {-# LANGUAGE TemplateHaskell #-}
> {-# LANGUAGE UnicodeSyntax #-}

NewEnvelopes
William Clements
Oct 2, 2026

> module PLib.Repro.NewEnvelopes where
>
> import Control.Lens hiding ( element )
> import Data.Maybe
> import qualified Data.Text               as T
> import PLib.Debug
> import PLib.Repro.Zone
> import PLib.SoundFont.Utility

volume and modulation envelopes =======================================================================================

Implement the SoundFont envelope model with specified:
  1. delay time                      0 → 0
  2. attack time                     0 → 1
  3. hold time                       1 → 1
  4. decay time                      1 → sus
  5. sustain attenuation level        ---
  6. release time                  sus → 0
          ______
         /      \
        /        \_____   5
       /               \
      /                 \
  ___/                   \
   1    2    3  4      6

Create a straight-line envelope generator with following phases:
   delay
   attack
   hold
   decay
   sustain
   release  

> data FixedDeltas where
>   FixedDeltas          ::
>     {  _ftDelay        :: Double
>      , _ftAttack       :: Double
>      , _ftHold         :: Double} → FixedDeltas
>   deriving Show
> defDeltas              :: FixedDeltas
> defDeltas                                = FixedDeltas 0 0 0
>
> data Decayer where
>   Decayer              ::
>     {  _dyTime         :: Double
>      , _dyDelta        :: Maybe Double} → Decayer
>   deriving Show
>
> data Decayers where
>   Decayers             ::
>     {  _dsDecay        :: Decayer
>      , _dsRelease      :: Decayer} → Decayers
>   deriving Show
> defDecayers            :: Decayers
> defDecayers                              = Decayers (Decayer 0 Nothing) (Decayer 0 Nothing)
>
> data DevEnv where
>   DevEnv               ::
>     {  _deEnvType      :: EnvType
>      , _deSustain      :: Double
>      , _deFixed        :: FixedDeltas
>      , _deDecayers     :: Decayers
>      , _deResult       :: Double}  → DevEnv
>   deriving Show
> initDevEnv             :: EnvType → DevEnv
> initDevEnv et                           = DevEnv et 0 defDeltas defDecayers 0
>
> makeLenses ''Decayer
> makeLenses ''Decayers
> makeLenses ''DevEnv
> makeLenses ''FixedDeltas

Executive =============================================================================================================

> makeDevEnv             :: PreZone → EnvType → DevEnv
> makeDevEnv pz envType                    = deFinal & deResult .~ result
>   where
>     result                               = eval deFinal
>
>     deInit                               = initDevEnv envType
>
>     deFinal                              =
>       foldl'
>         apply
>         deInit
>         [  initLevel
>          , initFixed
>          , initDecayers
>          , calcDecayerDeltas]
>       where apply de fun = fun de
>
>     initLevel deIn                       = deIn & (deSustain .~ fromTithe pz.pzSFZone.zSustainVolEnv True)
>
>     initFixed deIn                       = deIn & (deFixed . ftDelay .~ fromTimecents                 (whichDelay (deIn ^. deEnvType)))
>                                                 . (deFixed . ftAttack .~ fromTimecents                (whichAttack (deIn ^. deEnvType)))
>                                                 . (deFixed . ftHold .~ fromTimecents                  (whichHold (deIn ^. deEnvType)))
>
>     initDecayers deIn                    = deIn & (deDecayers . dsDecay . dyTime .~ fromTimecents     (whichDecay (deIn ^. deEnvType)))
>                                                 . (deDecayers . dsRelease . dyTime .~ fromTimecents   (whichRelease (deIn ^. deEnvType)))
>
>     calcDecayerDeltas deIn               =
>       let
>         attn                             = deIn ^. deSustain
>       in
>         deIn & (deDecayers . dsDecay %~ calcDecayerDelta attn)
>              . (deDecayers . dsRelease %~ calcDecayerDelta attn)
>
>     eval deIn                            = sumFixedDeltas (deIn ^. deFixed) + sumDecayers (deIn ^. deDecayers)
>
>     sumFixedDeltas fd                    = fd ^. ftDelay  +  fd ^. ftAttack  +  fd ^. ftHold
>     sumDecayers ds                       = fromMaybe 0 (ds ^. (dsDecay . dyDelta)) + fromMaybe 0 (ds ^. (dsRelease . dyDelta))
>     calcDecayerDelta attn dyIn           = dyIn & (dyDelta ?~ (dyIn ^. dyTime) / (attn * 100))
>
>     whichDelay envType
>       | envType == VolumeEnv             = pz.pzSFZone.zDelayVolEnv
>       | otherwise                        = pz.pzSFZone.zDelayModEnv
>
>     whichAttack envType
>       | envType == VolumeEnv             = pz.pzSFZone.zAttackVolEnv
>       | otherwise                        = pz.pzSFZone.zAttackModEnv
>
>     whichHold envType
>       | envType == VolumeEnv             = pz.pzSFZone.zHoldVolEnv
>       | otherwise                        = pz.pzSFZone.zHoldModEnv
>
>     whichDecay envType
>       | envType == VolumeEnv             = pz.pzSFZone.zDecayVolEnv
>       | otherwise                        = pz.pzSFZone.zDecayModEnv
>
>     whichRelease envType
>       | envType == VolumeEnv             = pz.pzSFZone.zReleaseVolEnv
>       | otherwise                        = pz.pzSFZone.zReleaseModEnv

If zReleaseVolEnv says it will take x seconds to fall 100 db, then it will take x/y/100 seconds to fall y db. 

x and y are determined by the values of zReleaseVolEnv and zSustainVolEnv. Then the needed release phase
delta time = x/y/100 !

After the delta times for the decayers are computed, we consult the envelope we have computed to see at what time
point it "vanishes" and that will be the drop-dead time.

The End