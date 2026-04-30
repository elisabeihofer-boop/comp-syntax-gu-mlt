--# -path=.:../abstract
concrete MicroLangGer of MicroLang = open MicroResGer, Prelude in {

-----------------------------------------------------
---------------- Grammar part -----------------------
-----------------------------------------------------

  lincat
    Utt = {s : Str} ;
    
    S  = {s : Str} ;
    VP = {verb : Verb ; compl : Str} ;
    Comp = {s : Str} ;
    AP = Adjective ;
    CN = Noun ;
    NP = {s : Case => Str ; a : Gender ; n : Number} ;
    Pron = {s : Case => Str ; a : Gender ; n : Number} ;
    Det = {s : Gender => Case => Str ; n : Number} ;
    Prep = {s : Str} ;
    V = Verb ;
    V2 = Verb2 ;
    A = Adjective ;
    N = Noun ;
    Adv = {s : Str} ;

  lin
    UttS s = s ;
    UttNP np = {s = np.s ! Acc} ;

    PredVPS np vp = {
      s = np.s ! Nom ++ vp.verb.s ! agr2vform (Agr np.a np.n Nom) ++ vp.compl
    } ;
      
    UseV v = {
      verb = v ;
      compl = [] ;
      } ;
      
    ComplV2 v2 np = {
      verb = v2 ;
      compl = v2.c ++ np.s ! Acc  -- NP object in the accusative, preposition first
      } ;
      
    UseComp comp = {
      verb = be_Verb ;     -- the verb is the copula "be"
      compl = comp.s
      } ;
      
    CompAP ap = {
      s = ap.s ! Pred ! Masc ! Sg ! Nom -- simplified default (adjectives in predicative position are not inflected)
    } ;
      
    AdvVP vp adv =
      vp ** {compl = vp.compl ++ adv.s} ;

    -- det: gender-sensitive article, noun: case_inflected form  
    DetCN det cn = {
      s = \\c => det.s ! cn.g ! c ++ cn.s ! det.n ! c ;
      a = cn.g ;
      n = det.n ;
    } ;
      
    UsePron p = p ;
       
    -- added fully inflected (gender, case) articles   
    the_Det = {
      n = Sg ;
      s = \\g, c => case <g, c> of {
        <Masc, Nom> => "der" ; <Masc, Acc> => "den" ; <Masc, Dat> => "dem" ; <Masc, Gen> => "des" ;
        <Fem,  Nom> => "die" ; <Fem,  Acc> => "die" ; <Fem,  Dat> => "der" ; <Fem,  Gen> => "der" ;
        <Neut, Nom> => "das" ; <Neut, Acc> => "das" ; <Neut, Dat> => "dem" ; <Neut, Gen> => "des"
      }
    } ;

    thePl_Det = {
      n = Pl ;
      s = \\g, c => case <g, c> of {
        <_, Nom> => "die" ; <_, Acc> => "die" ; <_, Dat> => "den" ; <_, Gen> => "der"
      }
    } ;

    a_Det = {
      n = Sg ;
      s = \\g, c => case <g, c> of {
        <Masc, Nom> => "ein"  ; <Masc, Acc> => "einen" ; <Masc, Dat> => "einem" ; <Masc, Gen> => "eines" ;
        <Fem,  Nom> => "eine" ; <Fem,  Acc> => "eine"  ; <Fem,  Dat> => "einer" ; <Fem,  Gen> => "einer" ;
        <Neut, Nom> => "ein"  ; <Neut, Acc> => "ein"   ; <Neut, Dat> => "einem" ; <Neut, Gen> => "eines"
      }
    } ;

    aPl_Det = {
      n = Pl ;
      s = \\g, c => "" 
    } ;
    
    UseN n = n ;
    
    -- simplified to always use the weak adjective declension
    AdjCN ap cn = {
      s = \\n, c => ap.s ! Weak ! cn.g ! n ! c ++ cn.s ! n ! c;
      g = cn.g
    } ;

    PositA a = a ;
    
  -- defaulting to dat instead of acc (simplified for german)
    PrepNP prep np = {s = prep.s ++ np.s ! Dat} ;

    in_Prep = {s = "in"} ;
    on_Prep = {s = "auf"} ;
    with_Prep = {s = "mit"} ;

    -- added case inflection for pronouns
    he_Pron = {
      s = table {
        Nom => "er" ; 
        Acc => "ihn" ;
        Dat => "ihm" ;
        Gen => "seiner"
        } ;
      a = Masc ;
      n = Sg ;
    } ;

    she_Pron = {
      s = table {
        Nom => "sie" ; 
        Acc => "sie" ;
        Dat => "ihr" ;
        Gen => "ihrer"
        } ;
      a = Fem ;
      n = Sg ;
    } ;

    they_Pron = {
      s = table {
        Nom => "sie" ; 
        Acc => "sie" ;
        Dat => "ihnen" ;
        Gen => "ihrer"
        } ;
      a = Neut ; -- plural gender is ambiguous
      n = Pl ;
    } ;

-----------------------------------------------------
---------------- Lexicon part -----------------------
-----------------------------------------------------

lin already_Adv = mkAdv "schon" ;
lin animal_N = mkN "Tier" "Tiere" ;
lin apple_N = mkN Masc "Apfel" "Äpfel" ;
lin baby_N = mkN "Baby" "Babys" ;
lin bad_A = mkA "schlecht" ;
lin beer_N = mkN "Bier" "Biere" ;
lin big_A = mkA "groß" ;
lin bike_N = mkN "Fahrrad" "Fahrräder" ; -- changed to bike from bicycle
lin bird_N = mkN Masc "Vogel" "Vögel" ;
lin black_A = mkA "schwarz" ;
lin blood_N = mkN "Blut" "Blute" ;
lin blue_A = mkA "blau" ;
lin boat_N = mkN "Boot" "Boote" ;
lin book_N = mkN "Buch" "Bücher" ;
lin boy_N = mkN Masc "Junge" "Jungen";
lin bread_N = mkN "Brot" "Brote" ;
lin break_V2 = mkV2 (lin V (strongVerb "brechen" "brich" "gebrochen")) ; -- defining the present, irregular stem, and past participle (no Präteritum for simplicity)
lin buy_V2 = mkV2 (mkV "kaufen" "gekauft") ; -- again, no Präteritum form, for simplicity
lin car_N = mkN "Auto" "Autos" ;
lin cat_N = mkN Fem "Katze" "Katzen" ;
lin child_N = mkN "Kind" "Kinder" ;
lin city_N = mkN Fem "Stadt" "Städte" ;
lin clean_A = mkA "sauber" ;
lin clever_A = mkA "schlau" ;
lin cloud_N = mkN Fem "Wolke" "Wolken" ;
lin cold_A = mkA "kalt" ;
lin come_V = mkV "kommen" "gekommen" ;
lin computer_N = mkN Masc "Computer" "Computer" ;
lin cow_N = mkN Fem "Kuh" "Kühe" ;
lin dirty_A = mkA "dreckig" ;
lin dog_N = mkN Masc "Hund" "Hunde" ;
lin drink_V2 = mkV2 (mkV "trinken" "getrunken") ;
lin eat_V2 = mkV2 (lin V (strongVerb "essen" "iss" "gegessen")) ;
lin find_V2 = mkV2 (mkV "finden" "gefunden") ;
lin fire_N = mkN "Feuer" "Feuer" ;
lin fish_N = mkN Masc "Fisch" "Fische" ;
lin flower_N = mkN Fem "Blume" "Blumen" ;
lin friend_N = mkN Masc "Freund" "Freunde" ;
lin girl_N = mkN "Mädchen" "Mädchen" ;
lin good_A = mkA "gut" ;
lin go_V = lin V (strongVerb "gehen" "geh" "gegangen") ;
lin grammar_N = mkN Fem "Grammatik" "Grammatiken" ;
lin green_A = mkA "grün" ;
lin heavy_A = mkA "schwer" ;
lin horse_N = mkN "Pferd" "Pferde" ;
lin hot_A = mkA "heiß" ;
lin house_N = mkN "Haus" "Häuser" ;
-- lin john_PN = mkPN "John" ;
lin jump_V = mkV "springen" "gesprungen" ;
lin kill_V2 = mkV2 (mkV "töten" "getötet") ;
-- lin know_VS = mkVS (mkV "wissen" "weiß" "gewusst") ;
lin language_N = mkN Fem "Sprache" "Sprachen" ;
lin live_V = mkV "leben" ;
lin love_V2 = mkV2 (mkV "lieben" "geliebt") ;
lin man_N = mkN Masc "Mann" "Männer" ;
lin milk_N = mkN Fem "Milch" "Milche" ; -- unsure if this is the correct plural form
lin music_N = mkN Fem "Musik" "Musiken" ;
lin new_A = mkA "neu" ;
lin now_Adv = mkAdv "jetzt" ;
lin old_A = mkA "alt" ;
-- lin paris_PN = mkPN "Paris" ;
lin play_V = mkV "spielen" ;
lin read_V2 = mkV2 (lin V (strongVerb "lesen" "lies" "gelesen")) ;
lin ready_A = mkA "bereit" ;
lin red_A = mkA "rot" ;
lin river_N = mkN Masc "Fluss" "Flüsse" ;
lin run_V = mkV "rennen" "gerannt" ;
lin sea_N = mkN "Meer" "Meere" ;
lin see_V2 = mkV2 (lin V (strongVerb "sehen" "sieh" "gesehen")) ;
lin ship_N = mkN "Schiff" "Schiffe" ;
lin sleep_V = lin V (strongVerb "schlafen" "schläf" "geschlafen") ;
lin small_A = mkA "klein" ;
lin star_N = mkN Masc "Stern" "Sterne" ;
lin swim_V = mkV "schwimmen" "geschwommen" ;
lin teach_V2 = mkV2 (mkV "unterrichten" "unterrichtet") ;
lin train_N = mkN Masc "Zug" "Züge" ;
lin travel_V = mkV "reisen" ;
lin tree_N = mkN Masc "Baum" "Bäume" ;
lin understand_V2 = mkV2 (mkV "verstehen" "verstanden") ;
lin wait_V2 = mkV2 (mkV "warten" "gewartet") "auf" ;
lin walk_V = lin V (strongVerb "laufen" "läuf" "gelaufen") ;
lin warm_A = mkA "warm" ;
lin water_N = mkN "Wasser" "Wasser" ;
lin white_A = mkA "weiß" ;
lin wine_N = mkN Masc "Wein" "Weine" ;
lin woman_N = mkN Fem "Frau" "Frauen" ;
lin yellow_A = mkA "gelb" ;
lin young_A = mkA "jung" ;

---------------------------
-- Paradigms part ---------
---------------------------

oper
  mkN = overload {
    mkN : Str -> Noun   -- default: regular neutral nouns (plural = singular + "e")
      = \n -> lin N (regNeutNoun n (n + "e")) ;
    mkN : Str -> Str -> Noun  -- neutral nouns with explicit plural
      = \sg,pl -> lin N (regNeutNoun sg pl) ;
    mkN : Gender -> Str -> Str -> Noun
      = \g, sg, pl -> case g of { -- recognizes gender too
        Masc => lin N (weakMascNoun sg pl) ;
        Fem => lin N (femNoun sg pl) ;
        Neut => lin N (regNeutNoun sg pl)
      } ;
    } ;

  mkA : Str -> A
    = \s -> lin A (regAdj s) ;

  mkV = overload {
    mkV : (inf : Str) -> V  -- fully regular verb
      = \inf -> lin V (regVerb inf) ;
    mkV : Str -> Str -> V  -- infinitive and past participle (no Präteritum)
      = \inf, pp -> case inf of {
          stem + "ten" => -- handles words like "warten" (wait)
              lin V (mkVerb 
                inf
                (stem + "te") (stem + "test") (stem + "tet")
                (stem + "ten") (stem + "tet") (stem + "ten")
                pp) ;
            stem + "den" => -- would handle words like "reden" (talk)
              lin V (mkVerb 
                inf
                (stem + "de") (stem + "dest") (stem + "det")
                (stem + "den") (stem + "det") (stem + "den")
                pp) ;

          stem + "en" =>
            lin V (mkVerb
                inf
                (stem + "e") (stem + "st") (stem + "t")
                (stem + "en") (stem + "t") (stem + "en")
                pp)
      } ;
    } ;

  mkV2 = overload {
    mkV2 : Str -> V2          -- regular verb with direct object
      = \s   -> lin V2 (regVerb s ** {c = []}) ;
    mkV2 : Str  -> Str -> V2  -- regular verb with preposition
      = \s,p -> lin V2 (regVerb s ** {c = p}) ;
    mkV2 : V -> V2            -- any verb with direct object
      = \v   -> lin V2 (v ** {c = []}) ;
    mkV2 : V -> Str -> V2     -- any verb with preposition
      = \v,p -> lin V2 (v ** {c = p}) ;
    } ;

  mkAdv : Str -> Adv
    = \s -> lin Adv {s = s} ;
  
  mkPrep : Str -> Prep
    = \s -> lin Prep {s = s} ;

}
