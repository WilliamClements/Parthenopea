> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE ScopedTypeVariables #-}
> {-# LANGUAGE UnicodeSyntax #-}

Debug
William Clements
February 2, 2025

> module PLib.Debug
>        (  aEqual
>         , diagnosticsEnabled
>         , notracer
>         , runTests
>         , runTestsQuietly
>         , traceAlways
>         , traceIf
>         , traceNever
>         , traceNot
>         , traceNow
>         , tracer
>         )
>         where
>
> import Data.Text ( Text )
> import qualified Data.Text               as T
> import qualified Data.Text.IO            as TIO
> import Debug.Trace
  
Tracing ===============================================================================================================

> traceIf, traceNow, traceAlways, traceNever, traceNot
>                        :: Text → a → a
> traceIf str expr                         = if diagnosticsEnabled then trace txt expr else expr
>                                              where txt = T.unpack str
> traceNow txt                             = trace $ T.unpack txt
> traceAlways                              = if diagnosticsLevel > 0 then traceNow else traceNot
> traceNever _ expr                        = expr
> traceNot _ expr                          = expr
>
> tracer                 :: ∀ a . Show a ⇒ Text → a → a
> tracer str x                             =
>   if diagnosticsLevel > 0
>     then traceNow (T.unwords [str, "=", T.show x]) x
>     else x
>
> notracer               :: ∀ a . Show a ⇒ Text → a → a
> notracer _ x                             = x

Test runner ===========================================================================================================

> aEqual                 :: ∀ a . (Eq a, Show a) ⇒ a → a → Bool
> aEqual x y
>   | x /= y                               = error (show x ++ " and " ++ show y ++ " had to be equal!?")
>   | otherwise                            = True
>
> runTests               :: [IO Bool] → IO ()
> runTests tests                           = do
>   results                                ← sequence tests
>   let nSuccesses::Int                    = foldl' (\n t → n + if t then 1 else 0) 0 results
>   TIO.putStrLn $ T.unwords ["results =", T.show results]
>   TIO.putStrLn $ T.unwords ["  ", T.show nSuccesses, "/", T.show $ length results]
>
> runTestsQuietly        :: [IO Bool] → IO Bool
> runTestsQuietly tests                    = do
>   results                                ← sequence tests
>   let nSuccesses                         = foldl' (\n t → n + if t then 1 else 0) 0 results
>   return (nSuccesses == length results)

Debugging Flags =======================================================================================================

> diagnosticsLevel       :: Rational
> diagnosticsLevel                         = 1/4
> 
> diagnosticsEnabled     :: Bool
> diagnosticsEnabled                       = diagnosticsLevel > 1/2

The End