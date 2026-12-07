{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Test.NotebookQuoteSpec (spec) where

import Data.Either (isLeft, isRight)
import qualified Data.Set as S
import qualified Data.Text as T
import Sabela.Handlers.Exec (cellBody)
import Sabela.Notebook (
    Html (..),
    css,
    htm,
    js,
    jsObj,
    jsVal,
    rgb,
 )
import Sabela.Notebook.Quote.Css (validateCss)
import Sabela.Notebook.Quote.Html (parseAndCheckHtml)
import Sabela.Notebook.Quote.Interpolate (Pos (..))
import Sabela.Notebook.Quote.Js (validateJs, validateJsWithNode)
import Sabela.Parse (cellNames)
import Sabela.Parse.Normalize (rewriteTopLevelLet, sanitizeTransport)
import Sabela.Parse.QuasiSpan (withMaskedQuasiQuotes)
import Test.Hspec

spec :: Spec
spec = describe "Sabela.Notebook HTML/JS/CSS quasiquoters" $ do
    it "escapes interpolated text in HTML while splicing Html raw" $ do
        let title = "A <script> & \"B\"" :: String
            inner = [htm|<span>safe</span>|]
            page = [htm|<div class="card"><h1>#{title}</h1>#{inner}</div>|]
        unHtml page
            `shouldBe` "<div class=\"card\"><h1>A &lt;script&gt; &amp; \"B\"</h1><span>safe</span></div>"

    it "escapes interpolated attributes in both unquoted and quoted positions" $ do
        let cls = "a\"b" :: String
            step = 7 :: Int
            el = [htm|<div class="row #{cls}" data-step=#{step}></div>|]
        unHtml el `shouldBe` "<div class=\"row a&quot;b\" data-step=\"7\"></div>"

    it "composes Css, Js, and typed JSON payloads inside [htm|...|]" $ do
        let accent = rgb 37 99 235
            styleBlock = [css|.sv-box { color: #{accent}; border-radius: 6px; }|]
            scriptBlock =
                [js|
const title = #{"hi </script>" :: String};
const nums = #{[1, 2, 3] :: [Int]};
const msg = `count=${nums.length}`;
|]
            payload =
                jsObj
                    [("n", jsVal (8 :: Int)), ("trying", jsVal (Just (1 :: Int, 2 :: Int, True)))]
            doc =
                [htm|
                  <style>#{styleBlock}</style>
                  <div class="sv-box"></div>
                  <script type="application/json">#{payload}</script>
                  <script>#{scriptBlock}</script>
                |]
        unHtml doc `shouldContain` "color: rgb(37,99,235);"
        unHtml doc `shouldContain` "\"trying\":[1,2,true]"
        unHtml doc `shouldContain` "\"hi \\u003c/script>\""
        unHtml doc `shouldContain` "`count=${nums.length}`"

    it "validates inline ES module <script type=\"module\"> inside [htm|...|]" $ do
        let host =
                [htm|
                  <div class="sv-3d"></div>
                  <script type="module">
                    import * as THREE from 'https://esm.sh/three@0.170.0';
                    const x = #{42 :: Int};
                    const y = x?.toString?.() ?? '0';
                  </script>
                |]
        unHtml host `shouldContain` "import * as THREE"
        unHtml host `shouldContain` "const x = 42;"

    it "rejects malformed HTML tags, void closers, and duplicate attributes" $ do
        parseAndCheckHtml (Pos 1 1) "<div><span></div>" `shouldSatisfy` isLeft
        parseAndCheckHtml (Pos 1 1) "<div><p>hi" `shouldSatisfy` isLeft
        parseAndCheckHtml (Pos 1 1) "<br></br>" `shouldSatisfy` isLeft
        parseAndCheckHtml (Pos 1 1) "<div id=\"a\" id=\"b\"></div>"
            `shouldSatisfy` isLeft
        parseAndCheckHtml (Pos 1 1) "<div class=\"unclosed></div>"
            `shouldSatisfy` isLeft
        parseAndCheckHtml (Pos 1 1) "<div><br><input type=\"range\"/></div>"
            `shouldSatisfy` isRight

    it "rejects invalid JS syntax and quoted #{...} interpolations" $ do
        validateJs (Pos 1 1) "const x = { a: 1;" `shouldSatisfy` isLeft
        validateJs (Pos 1 1) "const s = '#{x}';" `shouldSatisfy` isLeft
        validateJs (Pos 1 1) "const t = `unclosed ${x}`" `shouldSatisfy` isRight
        case validateJs (Pos 1 1) "function broken( { return 1; }" of
            Left _ -> pure ()
            Right segs -> do
                v8 <- validateJsWithNode (Pos 1 1) segs
                v8 `shouldSatisfy` isLeft

    it "rejects invalid CSS braces and </style breakout" $ do
        validateCss (Pos 1 1) ".a { color: red;" `shouldSatisfy` isLeft
        validateCss (Pos 1 1) ".a { content: '</style>'; }" `shouldSatisfy` isLeft
        validateCss (Pos 1 1) ".a { color: #{c}; }" `shouldSatisfy` isRight

    it "extracts reactive cellNames dependencies from #{...} interpolations" $ do
        let src =
                T.unlines
                    [ "view cfg = [htm|"
                    , "  <div>#{vcTitle cfg} - #{boardSize + 1}</div>"
                    , "  <script>#{svScript}</script>"
                    , "|]"
                    ]
            (defs, uses) = cellNames src
        defs `shouldBe` S.fromList ["view"]
        S.member "htm" uses `shouldBe` True
        S.member "vcTitle" uses `shouldBe` True
        S.member "boardSize" uses `shouldBe` True
        S.member "svScript" uses `shouldBe` True
        S.member "cfg" uses `shouldBe` False

    it "keeps multi-line quasiquotes with column-0 imports inside one GHCi block" $ do
        let src =
                T.unlines
                    [ "import Sabela.Notebook"
                    , ""
                    , "threeJs = [js|"
                    , "import * as THREE from 'https://esm.sh/three@0.170.0';"
                    , ""
                    , "let n = 0;"
                    , "|]"
                    , ""
                    , "answer = 42"
                    ]
            rendered = cellBody 5 src
        rendered `shouldSatisfy` T.isInfixOf "threeJs = [js|\nimport * as THREE"
        rendered `shouldSatisfy` T.isInfixOf "{-# LINE 3 \"sabela-cell-5\" #-}"
        rendered `shouldSatisfy` T.isInfixOf "{-# LINE 9 \"sabela-cell-5\" #-}"

    it
        "round-trips multi-line quasiquotes without adding blank lines or transport notes"
        $ do
            let src =
                    T.unlines
                        [ "view = [htm|"
                        , "  <div>hi</div>"
                        , "  <script>const x = 1;</script>"
                        , "|]"
                        , "  where"
                        , "    y = 2"
                        ]
            withMaskedQuasiQuotes id src `shouldBe` src
            sanitizeTransport src `shouldBe` (src, [])
            let jsLet = "script = [js|\nlet n = 0;\n|]\n"
            rewriteTopLevelLet jsLet `shouldBe` jsLet
