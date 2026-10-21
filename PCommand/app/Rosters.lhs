> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE UnicodeSyntax #-}
>
> module App.Rosters (makeJingleDB) where
>
> import Data.Map ( Map )
> import qualified Data.Map                as Map
> import Data.Text ( Text )
> import Euterpea.Music
> import PLib.Music.Baking
> import PLib.Music.SirenWork
> import PLib.SoundFont.Directives
> import Tunes.Cecil
> import Tunes.Covers
> import Tunes.Fanfare
> import Tunes.Opus131 ( opus131 )
> import Tunes.SunPyg
>
> makeJingleDB           :: Directives → Map Text [Song]
> makeJingleDB dives                       = Map.fromList jingleListList
>   where
>     jingleListList     :: [(Text, [Song])]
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
>        [ Song    "theFanfare"      (theFanfare False)          Map.empty []
>        , Song    "alice"           alice                       Map.empty []
>        , Song    "bob"             (bob 4)                     Map.empty []
>        , Song    "copper"          (copper 2)                  Map.empty []
>        , Song    "gold"            gold                        Map.empty []
>        , Song    "silver"          silver                      Map.empty []
>        , Song    "deyDumpDum"      (deyDumpDum False)          Map.empty []]
>     bjingles                             =
>        [ Song    "getCITM"         getCITM                     Map.empty []
>        , Song    "slot"            (slot 4)                    Map.empty []
>        , Song    "whelpNarp"       whelpNarp                   Map.empty []
>        , Song    "bill"            (bill 4)                    Map.empty []
>        , Song    "roger"           roger                       Map.empty []]
>     cjingles                             =
>        [ Song    "cecil"           cecil                       Map.empty []
>        , Song    "abby"            abby                        Map.empty []
>        , Song    "wj"              wj                          Map.empty []
>        , Song    "shelby"          shelby                      Map.empty []
>        , Song    "weHateHer"       weHateHer                   Map.empty []]
>     djingles                             =
>        [ Song    "waypostpurple"   waypostpurple               Map.empty []
>        , Song    "snake"           snake                       Map.empty []
>        , Song    "pendingtonArnt"  (pendingtonArnt 2)          Map.empty []
>        , Song    "ssailor"         ssailor                     Map.empty []]
>     ejingles                             =
>        [ Song    "kit"             kit                         Map.empty []
>        , Song    "pit"             pit                         Map.empty []
>        , Song    "dit"             dit                         Map.empty []
>        , Song    "rattan"          (cut 5 rattan)              Map.empty []]
>     njingles                             =
>        [ Song    "iboogie"         (iboogie dives)             Map.empty []
>        , Song    "opus131"         (opus131 dives)             Map.empty []
>        , Song    "bake"            (bakedJingle dives 93)      Map.empty []]
>     xjingles                             =
>        [ Song    "alice"           alice                       Map.empty []]
>     zjingles                             =
>        [ Song    "deathlessHorsie" (deathlessHorsie dives)     Map.empty []
>        , Song    "basicLick"       (basicLick dives)           Map.empty []
>        , Song    "sunPyg"          (sunPyg dives)              Map.empty []
>        , Song    "packardGoose"    (packardGoose dives)        Map.empty []]
