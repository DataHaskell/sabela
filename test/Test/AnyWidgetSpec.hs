{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE QuasiQuotes #-}

module Test.AnyWidgetSpec (spec) where

import Data.List (isInfixOf)
import GHC.Generics (Generic)
import Sabela.Notebook
import Sabela.Notebook.AnyWidget.Codec (decodeWidgetModel, encodeWidgetModel)
import Sabela.Notebook.Markup.Json (JsonVal (..), encodeJson, parseJson)
import Test.Hspec

data ReviewState = ReviewState
    { verdict :: String
    , score :: Int
    , notes :: Maybe String
    }
    deriving (Eq, Show, Generic, WidgetCodec)

spec :: Spec
spec = describe "Sabela.Notebook.AnyWidget & Json codec" $ do
    it "round-trips nested JSON values with escapes and unicode" $ do
        let val =
                JObj
                    [ ("code", JStr "f x =\n  \"hi\" \\ x")
                    , ("nums", JArr [JInt 1, JNum 2.5, JBool True, JNull])
                    ]
        parseJson (encodeJson val) `shouldBe` Just val

    it "round-trips scalar WidgetCodec values under the \"value\" trait" $ do
        let raw = unJsVal (encodeWidgetModel (42 :: Int))
        raw `shouldBe` "{\"value\":42}"
        decodeWidgetModel raw `shouldBe` Just (42 :: Int)

    it "maps Generic record fields 1-to-1 to AnyWidget model traits" $ do
        let st = ReviewState{verdict = "pass", score = 5, notes = Just "clean"}
            raw = unJsVal (encodeWidgetModel st)
        decodeWidgetModel raw `shouldBe` Just st

    it "renders AnyWidgetBuilder with CSS, read-only props, and decoded store state" $ do
        let st0 = ReviewState{verdict = "pending", score = 0, notes = Nothing}
            st1 = ReviewState{verdict = "pass", score = 9, notes = Just "lgtm"}
            builder =
                anyWidgetBuilder
                    "rev"
                    st0
                    [js|
                      export default {
                        render({ model, el }) {
                          el.textContent = model.get("verdict");
                        }
                      };
                    |]
                    `withStyle` [css|.bar { color: var(--sabela-accent); }|]
                    `withProps` [("snippet", jsVal ("main = pure ()" :: String))]
            store = [("rev", unJsVal (encodeWidgetModel st1))]
            (markup, decoded) = renderAnyWidgetBuilder "/*rt*/" builder "rev" "7" store
        decoded `shouldBe` st1
        markup `shouldSatisfy` isInfixOf "class=\"sabela-anywidget\""
        markup `shouldSatisfy` isInfixOf "data-aw-name=\"rev\""
        markup `shouldSatisfy` isInfixOf "class=\"sabela-aw-css\""
        markup `shouldSatisfy` isInfixOf "\"snippet\":\"main = pure ()\""
        markup `shouldSatisfy` isInfixOf "sabelaAnyWidgetMountAll()"

    it "round-trips GridPatch via dataEditorBuilder and applies ops accurately" $ do
        let b = dataEditorBuilder "tbl" ["id", "code"] ["Int", "Text"] [["1", "a"], ["2", "b"]] 2
            patch =
                GridPatch
                    [ SetCell 1 1 "f x =\n  x + 1"
                    , DupRow 0
                    , DelRow 0
                    , AddRow ["3", "c"]
                    ]
            store = [("tbl", unJsVal (encodeWidgetModel patch))]
            (markup, decoded) = renderAnyWidgetBuilder "/*rt*/" b "tbl" "3" store
        decoded `shouldBe` patch
        applyGridOps 2 [["1", "a"], ["2", "b"]] (gpOps decoded)
            `shouldBe` [["1", "a"], ["2", "f x =\n  x + 1"], ["3", "c"]]
        markup `shouldSatisfy` isInfixOf "sabelaGridMountAnyWidget"
        markup `shouldSatisfy` isInfixOf "class=\"sabela-anywidget\""

    it "round-trips scatterBuilder selection indices and props" $ do
        let cfg = defaultScatterConfig{scTitle = "Wave", scColor = "tomato"}
            b = scatterBuilder "sc" cfg [(0.0, 1.0), (2.0, 3.0)]
            store = [("sc", "{\"value\":[0,1]}")]
            (markup, sel) = renderAnyWidgetBuilder "/*rt*/" b "sc" "4" store
        sel `shouldBe` [0, 1]
        markup `shouldSatisfy` isInfixOf "sabelaScatterMountAnyWidget"
        markup `shouldSatisfy` isInfixOf "\"title\":\"Wave\""

    it "round-trips all five Standard AnyWidgetBuilders (slider, dropdown, checkbox, textInput, button)" $ do
        let (_, sVal) =
                renderAnyWidgetBuilder "/*rt*/" (sliderBuilder "s" (10 :: Int) 0 100) "s" "1" [("s", "{\"value\":42}")]
            (_, dVal) =
                renderAnyWidgetBuilder "/*rt*/" (dropdownBuilder "d" ["a", "b"] "a") "d" "1" [("d", "{\"value\":\"b\"}")]
            (_, cVal) =
                renderAnyWidgetBuilder "/*rt*/" (checkboxBuilder "c" False) "c" "1" [("c", "{\"value\":true}")]
            (_, tVal) =
                renderAnyWidgetBuilder "/*rt*/" (textInputBuilder "t" "hi") "t" "1" [("t", "{\"value\":\"hello\"}")]
            (_, bVal) =
                renderAnyWidgetBuilder "/*rt*/" (buttonBuilder "Go" "b") "b" "1" [("b", "{\"value\":[]}")]
        sVal `shouldBe` 42
        dVal `shouldBe` "b"
        cVal `shouldBe` True
        tVal `shouldBe` "hello"
        bVal `shouldBe` Just ()
