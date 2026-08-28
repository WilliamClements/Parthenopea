> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE UnicodeSyntax #-}

BootTest
William Clements
January 7, 2025

> module PLib.SoundFont.BootTest ( bootTests ) where
>
> import PLib.SoundFont.SFSpec
> import PLib.SoundFont.Scoring
>
> deadrd                 :: ∀ k . SFKeyType k ⇒ k → ResultDispositions → Bool
> deadrd k rd                              = dropped (inspect k rd)

Boot-related tests ====================================================================================================

> nonFatalScanIsNotFatal, fatalScanIsFatal, rescuedScanIsNotFatal, noNewsIsGoodNews1, noNewsIsGoodNews2
>                        :: IO Bool
> correctlyJudgesDispoFatal, correctlyJudgesDispoNonFatal, orderIndependence1, orderIndependence2
>                        :: IO Bool
>
> bootTests              :: [IO Bool]
> bootTests                                = [  nonFatalScanIsNotFatal
>                                             , fatalScanIsFatal
>                                             , rescuedScanIsNotFatal
>                                             , noNewsIsGoodNews1
>                                             , noNewsIsGoodNews2
>                                             , correctlyJudgesDispoFatal
>                                             , correctlyJudgesDispoNonFatal
>                                             , orderIndependence1
>                                             , orderIndependence2]
>
> nonFatalScanIsNotFatal                   = do
>   let ss                                 = [Scan Accepted ToProgram "nonFatalScanIsNotFatal" noClue]
>   return $ not $ dropped ss
>
> fatalScanIsFatal                         = do
>   let ss                                 = [Scan Violated NoZones "fatalScanIsFatal" noClue]
>   return $ dropped ss
>
> rescuedScanIsNotFatal                    = do
>   let fName                              = "rescuedScanIsNotFatal"
>   let viol                               = Scan Violated NoZones fName noClue
>   let resc                               = Scan Rescued  NoZones fName noClue
>   let ss                                 = [viol, resc]
>   return $ not $ dropped ss
>
> noNewsIsGoodNews1                        = do
>   let pergm                              = stdPerGMKey 0 0
>   return $ not $ deadrd pergm virginrd
>
> noNewsIsGoodNews2                        = do
>   let pergm                              = stdPerGMKey 0 0
>   let rd                                 = dispose pergm [] virginrd
>   return $ not $ deadrd pergm rd
>
> correctlyJudgesDispoFatal               = do
>   let fName                              = "correctlyJudgesDispoFatal"
>   let pergm                              = stdPerGMKey 0 0
>   let rd                                 = dispose pergm [Scan Violated NoZones fName noClue] virginrd
>   return $ deadrd pergm rd
>
> correctlyJudgesDispoNonFatal            = do
>   let fName                              = "correctlyJudgesDispoNonFatal"
>   let pergm                              = stdPerGMKey 0 0
>   let rd                                 = dispose pergm [Scan Accepted ToProgram fName noClue] virginrd
>   return $ not $ deadrd pergm rd
>
> orderIndependence1                       = do
>   let fName                              = "orderIndependence1"
>   let order1                             = [Scan Accepted ToProgram      fName noClue,  Scan Violated NoZones fName noClue]
>   let order2                             = [Scan Violated NoZones fName noClue,  Scan Accepted ToProgram fName noClue]
>   return $ dropped order1 && dropped order2
>
> orderIndependence2                       = do
>   let fName                              = "orderIndependence2"
>   let order1                             = [Scan Violated NoZones fName noClue,  Scan Rescued NoZones fName noClue]
>   let order2                             = [Scan Rescued NoZones fName noClue,   Scan Violated NoZones fName noClue]
>   return $ not (dropped order1) && not (dropped order2)

The End