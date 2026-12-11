{-
Welcome to a Spago project!
-}
{ name = "my-project"
, dependencies =
  [ "aff"
  , "arrays"
  , "console"
  , "effect"
  , "halogen"
  , "halogen-svg-elems"
  , "js-timers"
  , "math"
  , "maybe"
  , "prelude"
  , "tuples"
  ]
, packages = ./packages.dhall
, sources = [ "src/**/*.purs", "test/**/*.purs" ]
}
