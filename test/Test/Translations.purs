module Test.Translations where

import Prelude

import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)
import Translations.Plural (eastSlavic, polish)

translationsSpec :: Spec Unit
translationsSpec = describe "plural forms" do
  let forms = { one: "one", few: "few", many: "many" }

  it "are chosen in East Slavic languages" do
    map (flip eastSlavic forms) [ 0, 1, 2, 5, 11, 12, 21, 22, 111, 112 ]
      `shouldEqual` [ "many", "one", "few", "many", "many", "many", "one", "few", "many", "many" ]

  it "are chosen in Polish" do
    map (flip polish forms) [ 0, 1, 2, 5, 11, 12, 21, 22, 111, 112 ]
      `shouldEqual` [ "many", "one", "few", "many", "many", "many", "many", "few", "many", "many" ]
