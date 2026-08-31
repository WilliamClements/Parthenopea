> {-# LANGUAGE OverloadedStrings #-}
> {-# LANGUAGE UnicodeSyntax #-}

PassageTest
William Clements
August 15, 2025

> module PLib.Music.PassageTest ( passageTests ) where
>
> import Data.Ratio ( (%) )
> import Data.Text ( Text )
> import qualified Data.Text               as T
> import qualified Data.Text.IO            as TIO
> import qualified Data.Vector.Strict      as VB
> import Euterpea.Music
> import PLib.Music.Passage
> import PLib.Music.Siren
> import PLib.Repro.Chart
> import PLib.Repro.Emission
> import PLib.SoundFont.Directives
> import PLib.SoundFont.PassageReport (summarizeOnePassage)
  
Implement Passage Test ================================================================================================

> passageTests           :: [IO Bool]
> twoMarkedNotes, twoInflectedNotes, threeNotesWithRests, fourMarksWork, fourInflectionsWork, tripletsWork, bellCurve
>                        :: IO Bool
> passageTests                             =
>    [twoMarkedNotes
>   , twoInflectedNotes
>   , threeNotesWithRests
>   , fourMarksWork
>   , fourInflectionsWork
>   , tripletsWork
>   , bellCurve]
>
> aMarkings, bMarkings, cMarkings, dMarkings, eMarkings, fMarkings, gMarkings
>                        :: VB.Vector Marking
> aMarkings                                = expandMarkings [Mark PP, Mark FF]
> bMarkings                                = expandMarkings [Inflect PP, Inflect FF]
> cMarkings                                = expandMarkings [Mark SF, Inflect FF, Mark P]
> dMarkings                                = expandMarkings [Mark PPP, Mark P, Mark P, Mark FF]
> eMarkings                                = expandMarkings [Inflect PPP, Inflect PP, Inflect P, Inflect FF]
> fMarkings                                = expandMarkings [Inflect SF, SpanN 2, Inflect FF, Inflect P, Inflect FF]
> gMarkings                                = expandMarkings [Inflect PP, SpanN 2, Inflect FF, SpanN 2, Inflect PP]
>
> aSnippet, bSnippet, cSnippet, dSnippet, eSnippet
>                        :: Music Pitch
> aSnippet                                 = line [a 4 qn, b 4 qn]
> bSnippet                                 = line [c 3 hn, rest qn, g 3 qn, rest hn, b 3 qn]
> cSnippet                                 = line [c 4 hn, rest qn, d 4 qn, rest hn, b 3 qn, rest sn, a 3 sn]
> dSnippet                                 = line [d 5 qn, d 5 en, e 5 en, t32 [d 5 en, cs 5 en, b 4 en]]
> eSnippet                                 = line [addDur qn [c 4, d 4, e 4, f 4], addDur (2 % 3) [e 4, d 4, c 4]]
>
> testDirectives         :: Directives
> testDirectives                           = defDirectives{synthSwitches = defSynthSwitches{useInflections = True}}
>
> doPassageTest          :: Text → VB.Vector Marking → Music Pitch → IO Bool
> doPassageTest tName ms music             = do
>   TIO.putStrLn tName
>
>   let meks                               = enrichPassage testDirectives defBandPart ms music
>
>   let summs                              = T.pack $ reapEmissions (summarizeOnePassage meks)
>   chartPoints "PassageTest" (T.unpack tName) (chartPassage meks)
>   TIO.putStrLn summs
>   return True
> 
> twoMarkedNotes                           = doPassageTest "twoMarkedNotes"            aMarkings      aSnippet
> twoInflectedNotes                        = doPassageTest "twoInflectedNotes"         bMarkings      aSnippet
> threeNotesWithRests                      = doPassageTest "threeNotesWithRests"       cMarkings      bSnippet
> fourMarksWork                            = doPassageTest "fourMarksWork"             dMarkings      cSnippet
> fourInflectionsWork                      = doPassageTest "fourInflectionsWork"       eMarkings      cSnippet
> tripletsWork                             = doPassageTest "tripletsWork"              fMarkings      dSnippet
> bellCurve                                = doPassageTest "bellCurve"                 gMarkings      eSnippet

The End 