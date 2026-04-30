resource MicroResGer = open Prelude in {

param
  Number = Sg | Pl ;
  Case = Nom | Acc | Dat | Gen ; -- all four German cases
  Gender = Masc | Fem | Neut ; -- all three German grammatical genders


  Agreement = Agr Gender Number Case ;
  Person = P1 | P2 | P3 ;

  VForm = VInf | VPres Person Number | VPastPart ; -- leaving out Präteritum and Konjunktiv (simplified grammar)

  AdjForm = Strong | Weak | Pred ; -- different adjective declensions in German (also simplified)

oper
  Noun : Type = {
    s : Number => Case => Str ;
    g : Gender
  } ;

  -- core noun paradigm (fully explixit nouns)
  mkNoun : 
    Gender -> 
    Str -> Str -> Str -> Str ->   -- singular: Nom Acc Dat Gen
    Str -> Str -> Str -> Str ->   -- plural: Nom Acc Dat Gen
    Noun =
  \g,nomSg,accSg,datSg,genSg,nomPl,accPl,datPl,genPl -> {
    g = g ;
    s = table {
      Sg => table {
        Nom => nomSg ;
        Acc => accSg ;
        Dat => datSg ;
        Gen => genSg
      } ;
      Pl => table {
        Nom => nomPl ;
        Acc => accPl ;
        Dat => datPl ;
        Gen => genPl
      }
    }
  } ;

-- german noun classes (a selection of them at least)

  -- weak masculine nouns (Junge, Mensch, Student)
  weakMascNoun : Str -> Str -> Noun =
    \sg, pl -> mkNoun Masc
      sg (sg + "en") (sg + "en") (sg + "en")
      pl pl pl pl ;

  -- regular feminine nouns (Frau, Katze, Stadt)
  femNoun : Str -> Str -> Noun =
    \sg, pl ->
      mkNoun Fem
        sg sg sg sg
        pl pl pl pl ;

  -- helper oper to check the string in dat pl for the neutral nouns
  addN : Str -> Str =
    \pl -> case pl of {
      _ + "n" => pl ;
      _ + "s" => pl ;
      _       => pl + "n"
    } ;

  -- neutral nouns (Kind, Haus, Buch): approximation (often irregular)
  regNeutNoun : Str -> Str -> Noun =
    \sg, pl ->
      mkNoun Neut
        sg sg sg (sg + "s")
        pl pl (addN pl) pl ;

-- example forms:

  mann_N = mkNoun Masc
      "Mann" "Mann" "Mann" "Mannes"
      "Männer" "Männer" "Männern" "Männer" ;

  frau_N = femNoun
      "Frau" "Frauen" ;

  junge_N = weakMascNoun "Junge" "Jungen" ;

  kind_N = regNeutNoun
      "Kind" "Kinder" ;


-- adding adjectives

  Adjective : Type = {
    s : AdjForm => Gender => Number => Case => Str
  } ;

  -- regular (weak and strong) adjectives (simplified): full paradigm
  regAdj : Str -> Adjective =
    \stem -> {
      s = \\af, g, n, c => case <af, g, n, c> of {
        <Weak, Masc, Sg, Nom> => stem + "e" ;
        <Weak, Masc, Sg, _ > => stem + "en" ;
        <Weak, Fem, Sg, Nom> => stem + "e" ;
        <Weak, Fem, Sg, Acc> => stem + "e" ;
        <Weak, Fem, Sg, _ > => stem + "en" ;
        <Weak, Neut, Sg, Nom> => stem + "e" ;
        <Weak, Neut, Sg, Acc> => stem + "e" ;
        <Weak, Neut, Sg, _ > => stem + "en" ;
        <Weak, _, Pl, _ > => stem + "en" ;

        <Strong, Masc, Sg, Nom> => stem + "er" ;
        <Strong, Masc, Sg, Acc> => stem + "en" ;
        <Strong, Masc, Sg, Dat> => stem + "em" ;
        <Strong, Masc, Sg, Gen> => stem + "en" ;
        <Strong, Fem, Sg, Nom> => stem + "e" ;
        <Strong, Fem, Sg, Acc> => stem + "e" ;
        <Strong, Fem, Sg, Dat> => stem + "er" ;
        <Strong, Fem, Sg, Gen> => stem + "er" ;
        <Strong, Neut, Sg, Nom> => stem + "es" ;
        <Strong, Neut, Sg, Acc> => stem + "es" ;
        <Strong, Neut, Sg, Dat> => stem + "em" ;
        <Strong, Neut, Sg, Gen> => stem + "en" ;
        <Strong, _, Pl, Nom> => stem + "e" ;
        <Strong, _, Pl, Acc> => stem + "e" ;
        <Strong, _, Pl, Dat> => stem + "en" ;
        <Strong, _, Pl, Gen> => stem + "en";

        <Pred, _, _, _> => stem -- adjectives in predicate position are not inflected
      }
    } ;


-- example adjectives
  groß_A = regAdj "groß" ;
  klein_A = regAdj "klein";
  alt_A = regAdj "alt" ;

  Verb : Type = {s : VForm => Str} ;

  -- verb core paradigm
  mkVerb :
    Str ->                -- infinitive
    Str -> Str -> Str ->  -- pres: 1sg, 2sg, 3sg
    Str -> Str -> Str ->  -- pres: 1pl, 2pl, 3pl
    Str ->                -- past participle
    Verb =
  \inf, p1sg, p2sg, p3sg, p1pl, p2pl, p3pl, pp -> {
    s = table {
      VInf => inf ;

      VPres P1 Sg => p1sg ;
      VPres P2 Sg => p2sg ;
      VPres P3 Sg => p3sg ;

      VPres P1 Pl => p1pl ;
      VPres P2 Pl => p2pl ;
      VPres P3 Pl => p3pl ;

      VPastPart => pp
    }
  } ;

  -- weak / regular verbs
  regVerb : Str -> Verb =
    \inf -> case inf of {
      stem + "ten" => -- handles words like "warten" (wait)
        mkVerb inf
        (stem + "te") (stem + "test") (stem + "tet")
        (stem + "ten") (stem + "tet") (stem + "ten")
        ("ge" + stem + "tet") ;
      stem + "den" => -- would handle words like "reden" (talk)
        mkVerb inf
          (stem + "de") (stem + "dest") (stem + "det")
          (stem + "den") (stem + "det") (stem + "den")
          ("ge" + stem + "det") ;
      stem + "en" => -- removes "en" from the infitive form to get the stem
        mkVerb inf
          (stem + "e") (stem + "st") (stem + "t")
          (stem + "en") (stem + "t") (stem + "en")
          ("ge" + stem + "t") -- past participate
    } ;

  -- strong verbs (very simplified)
  strongVerb : Str -> Str -> Str -> Verb =
    \inf, stemAlt, pp -> case inf of {
      stem + "en" =>
        mkVerb inf
          (stem + "e") (stemAlt + "st") (stemAlt + "t")
          (stem + "en") (stem + "t") (stem + "en")
          pp 
    } ;

-- example verbs

  -- regular verb
  machen_V = 
    mkVerb
      "machen"
      "mache" "machst" "macht"
      "machen" "macht" "machen"
      "gemacht" ;

  -- strong verb
  sehen_V =
    mkVerb
      "sehen"
      "sehe" "siehst" "sieht"
      "sehen" "seht" "sehen"
      "gesehen" ;

  -- irregular verb (sein)
  be_Verb : Verb =
    mkVerb
      "sein"
      "bin" "bist" "ist"
      "sind" "seid" "sind"
      "gewesen" ;

-- transitive verb + complement marker (?)
Verb2 : Type = Verb ** {c : Str} ;


---s a very simplified verb agreement function for Micro
  agr2vform : Agreement -> VForm = \a -> case a of {
    Agr _ n _ => VPres P3 n -- always P3 (simplified)
    } ;

}
