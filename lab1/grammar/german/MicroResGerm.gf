resource MicroResGerm = open Prelude in {

param
  Number = Sg | Pl ;
  Case = Nom | Acc | Dat | Gen ;
  Gender = Masc | Fem | Neut ;


  Agreement = Agr Gender Number Case ; ---s Person to be added

  -- all forms of normal Eng verbs, although not yet used in MiniGrammar
  Person = P1 | P2 | P3 ;

  VForm = VInf | VPres Person Number | VPastPart ; 

oper
  Noun : Type = {
    s : Number => Case => Str ;
    g : Gender
  } ;

-- oper ???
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

-- german noun classes

-- oper ???
  -- weak masculine nouns (Junge, Mensch, Student)
  weakMascNoun : Str -> Str -> Noun =
    \sg, pl -> mkNoun Masc
      sg sg (sg + "en") (sg + "en")
      pl pl (pl + "n") pl ;

-- oper ???
  -- regular feminine nouns (Frau, Katze, Stadt)
  femNoun : Str -> Str -> Noun =
    \sg, pl ->
      mkNoun Fem
        sg sg sg sg
        pl pl pl pl ;

-- oper ???
  -- neutral nouns (Kind, Haus, Buch): approximation (often irregular)
  regNeutNoun : Str -> Str -> Noun =
    \sg, pl ->
      mkNoun Neut
        sg sg sg (sg + "s") --genSg
        pl pl (pl + "n") pl ; -- pl pl pl pl ?

--oper ???
  -- nouns with the Umlaut in plural
  umlautPlural : Str -> Str =
    \sg -> mkNoun

--oper ???
  -- irregular nouns
  irregNoun : Gender ->
    Str -> Str -> Str -> Str ->
    Str -> Str -> Str -> Str ->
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

-- example forms:

-- oper???
  mann_N = irregNoun Masc
      "Mann" "Mann" "Mann" "Mannes"
      "Männer" "Männer" "Männern" "Männer" ;

-- oper???
  frau_N = femNoun
      "Frau" "Frauen" ;

  junge_N = weakMascNoun "Junge" "Jungen" ;

-- oper ???
  kind_N = regNeutNoun
      "Kind" "Kinder" ;



  Adjective : Type = {s : Str} ;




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
    \inf ->
      mkVerb
        inf
        (inf + "e") (inf + "st") (inf + "t")
        (inf + "en") (inf + "t") (inf + "en")
        (inf + "t") ;

-- past participate
  geVerb : Str -> =
    \stem -> "ge" + stem + "t" ;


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

  -- irregular verb ???? (sein) ??

  -- regular verbs with predictable variations
  --smartVerb : Str -> Verb = \inf -> case inf of {
     --pl  +  ("a"|"e"|"i"|"o"|"u") + "y" => regVerb inf ;
     --cr  +  "y" =>  mkVerb inf (cr + "ies") (cr + "ied") (cr + "ied") (inf + "ing") ;
     --lov + "e"  => mkVerb inf (inf + "s") (lov + "ed") (lov + "ed") (lov + "ing") ;
     --kis + ("s"|"sh"|"x"|"o") => mkVerb inf (inf + "es") (inf + "ed") (inf + "ed") (inf + "ing") ;
     _ --=> regVerb inf
     --} ;

  -- normal irregular verbs e.g. drink,drank,drunk
  --irregVerb : (inf,past,pastpart : Str) -> Verb =
    --\inf,past,pastpart ->
      --let verb = smartVerb inf
      --in mkVerb inf (verb.s ! PresSg3) past pastpart (verb.s ! PresPart) ;   

  -- two-place verb with "case" as preposition; for transitive verbs, c=[]
  Verb2 : Type = Verb ** {c : Str} ;

  be_Verb : Verb = mkVerb "are" "is" "was" "been" "being" ; ---s to be generalized


---s a very simplified verb agreement function for Micro
  agr2vform : Agreement -> VForm = \a -> case a of {
    Agr _ n _ => VPres P3 n
    } ;

}
