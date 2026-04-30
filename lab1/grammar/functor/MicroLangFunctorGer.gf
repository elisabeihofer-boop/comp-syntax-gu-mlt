--# -path=.:../abstract

concrete MicroLangFunctorGer of MicroLang = MicroLangFunctor with
  (Grammar = GrammarGer),
  (Syntax = SyntaxGer),
  (Lexicon = LexiconGer)
  ;
  