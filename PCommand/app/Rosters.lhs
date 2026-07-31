> {-# LANGUAGE UnicodeSyntax #-}
>
> module App.Rosters (makeJingleDB) where
>
> import Tunes.Cecil
> import Tunes.Covers
> import Data.Map ( Map )
> import qualified Data.Map                as Map
> import Tunes.Fanfare
> import Tunes.Opus131 ( opus131 )
> import PLib.Music.Baking
> import PLib.Music.Siren
> import PLib.SoundFont.Directives
> import Tunes.SunPyg
>
> makeJingleDB           :: Directives → Map String [Song]
> makeJingleDB dives                       = Map.fromList jingleListList
>   where
>     jingleListList     :: [(String, [Song])]
>     jingleListList                       =
>       [("+ajingles",       ajingles)
>      , ("+bjingles",       bjingles)
>      , ("+cjingles",       cjingles)
>      , ("+djingles",       djingles)
>      , ("+ejingles",       ejingles)
>      , ("+njingles",       njingles)
>      , ("+xjingles",       xjingles)
>      , ("+zjingles",       zjingles)
>      , ("+all",            ajingles ++ bjingles ++ cjingles ++ djingles ++ ejingles ++ njingles ++ zjingles)]
>   
>     ajingles, bjingles, cjingles, djingles, ejingles, njingles, zjingles
>                        :: [Song]
>     ajingles                             =
>        [ Song    "theFanfare"      (theFanfare False)          Map.empty (Left "")
>        , Song    "alice"           alice                       Map.empty (Left "")
>        , Song    "bob"             (bob 4)                     Map.empty (Left "")
>        , Song    "copper"          (copper 2)                  Map.empty (Left "")
>        , Song    "gold"            gold                        Map.empty (Left "")
>        , Song    "silver"          silver                      Map.empty (Left "")
>        , Song    "deyDumpDum"      (deyDumpDum False)          Map.empty (Left "")]
>     bjingles                             =
>        [ Song    "getCITM"         getCITM                     Map.empty (Left "")
>        , Song    "slot"            (slot 4)                    Map.empty (Left "")
>        , Song    "whelpNarp"       whelpNarp                   Map.empty (Left "")
>        , Song    "bill"            (bill 4)                    Map.empty (Left "")
>        , Song    "roger"           roger                       Map.empty (Left "")]
>     cjingles                             =
>        [ Song    "cecil"           cecil                       Map.empty (Left "")
>        , Song    "abby"            abby                        Map.empty (Left "")
>        , Song    "wj"              wj                          Map.empty (Left "")
>        , Song    "shelby"          shelby                      Map.empty (Left "")
>        , Song    "weHateHer"       weHateHer                   Map.empty (Left "")]
>     djingles                             =
>        [ Song    "waypostpurple"   waypostpurple               Map.empty (Left "")
>        , Song    "snake"           snake                       Map.empty (Left "")
>        , Song    "pendingtonArnt"  (pendingtonArnt 2)          Map.empty (Left "")
>        , Song    "ssailor"         ssailor                     Map.empty (Left "")]
>     ejingles                             =
>        [ Song    "kit"             kit                         Map.empty (Left "")
>        , Song    "pit"             pit                         Map.empty (Left "")
>        , Song    "dit"             dit                         Map.empty (Left "")
>        , Song    "rattan"          rattan                      Map.empty (Left "")]
>     njingles                             =
>        [ Song    "iboogie"         (iboogie dives)             Map.empty (Left "")
>        , Song    "opus131"         (opus131 dives)             Map.empty (Left "")
>        , Song    "bake"            (bakedJingle dives 93)      Map.empty (Left "")]
>     xjingles                             =
>        [ Song    "whelpNarp"       whelpNarp                   Map.empty (Left "")]
>     zjingles                             =
>        [ Song    "deathlessHorsie" (deathlessHorsie dives)     Map.empty (Left "")
>        , Song    "basicLick"       (basicLick dives)           Map.empty (Left "")
>        , Song    "sunPyg"          (sunPyg dives)              Map.empty (Left "")
>        , Song    "packardGoose"    (packardGoose dives)        Map.empty (Left "")]
