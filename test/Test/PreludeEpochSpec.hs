{-# LANGUAGE OverloadedStrings #-}

module Test.PreludeEpochSpec (spec) where

import qualified Data.Set as S

import Sabela.Output.PreludeScope (disturbsPreludeScope, preludeNames)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "disturbsPreludeScope (must the prelude go back in?)" $ do
    describe "ordinary cells leave it standing" $ do
        it "definitions and expressions" $
            disturbsPreludeScope "x = 1\nprint x" `shouldBe` False
        it "imports" $
            disturbsPreludeScope "import qualified Data.Map as M" `shouldBe` False
        it "flag-setting commands" $
            disturbsPreludeScope ":set -XOverloadedStrings" `shouldBe` False
        it "a colon inside an expression" $
            disturbsPreludeScope "xs = 1 : [2]" `shouldBe` False
        it "type queries" $
            disturbsPreludeScope ":type map" `shouldBe` False

    describe "the prelude's own names are known" $
        it "includes the bridge exporter and the display class method" $ do
            S.member "exportBridge" preludeNames `shouldBe` True
            S.member "displayMime_" preludeNames `shouldBe` True

    describe "shadowing a harness name takes it out" $ do
        it "redefining exportBridge" $
            disturbsPreludeScope "exportBridge _ _ = error \"shadowed\"" `shouldBe` True
        it "redefining a _sabela helper the prelude does not define" $
            disturbsPreludeScope "_sabelaEvalPure _ = pure \"x\"" `shouldBe` True

    describe "scope-resetting commands take it out" $ do
        it ":module and its abbreviation" $ do
            disturbsPreludeScope ":module + Data.Char" `shouldBe` True
            disturbsPreludeScope ":m + Data.Char" `shouldBe` True
        it ":load and :reload, abbreviated or not" $ do
            disturbsPreludeScope ":load Foo.hs" `shouldBe` True
            disturbsPreludeScope ":l Foo.hs" `shouldBe` True
            disturbsPreludeScope ":r" `shouldBe` True
        it "a command on an indented later line" $
            disturbsPreludeScope "x = 1\n  :add Foo.hs" `shouldBe` True
