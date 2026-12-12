{-
Welcome to a Spago project!
You can edit this file as you like.

Need help? See the following resources:
- Spago documentation: https://github.com/purescript/spago
- Dhall language tour: https://docs.dhall-lang.org/tutorials/Language-Tour.html

When creating a new Spago project, you can use
`spago init --no-comments` or `spago init -C`
to generate this file without the comments in this block.
-}
{ name = "my-project"
, dependencies =
  [ "aff"
  , "arrays"
  , "console"
  , "convertable-options"
  , "datetime"
  , "effect"
  , "either"
  , "exceptions"
  , "foldable-traversable"
  , "foreign"
  , "foreign-object"
  , "integers"
  , "maybe"
  , "newtype"
  , "now"
  , "numbers"
  , "ordered-collections"
  , "prelude"
  , "profunctor"
  , "qualified-do"
  , "random"
  , "record"
  , "refs"
  , "strings"
  , "transformers"
  , "tuples"
  , "unsafe-coerce"
  , "variant"
  ]
  -- the tests' own: the lens family at `(->)`, beside extras/lenses
  # [ "profunctor-lenses" ]
, packages = ./packages.dhall
, sources =
  [ "src/**/*.purs"
  , "extras/**/*.purs"
  , "test/**/*.purs"
  , "demo/7guis/**/*.purs"
  , "demo/nguis/**/*.purs"
  , "demo/diner/**/*.purs"
  , "demo/laws/**/*.purs"
  ]
}
