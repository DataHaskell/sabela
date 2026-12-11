{-# LANGUAGE OverloadedStrings #-}

module Test.NotebookExportSpec (spec) where

import qualified Data.ByteString.Lazy as LBS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Sabela.Dashboard (renderStaticDashboard, renderStaticNotebook)
import Sabela.Handlers (editRequiresRun, updateCellSource)
import Sabela.Model (
    Cell (..),
    CellType (..),
    MimeType (..),
    Notebook (..),
    OutputItem (..),
 )
import Sabela.Server.Export (notebookHtmlName)
import Sabela.SessionTypes (CellLang (..))
import Test.Hspec

template :: Text
template = "<html><body><script>/*__SABELA_INJECT__*/</script></body></html>"

renderNotebook :: Notebook -> Text -> Text
renderNotebook nb md =
    TE.decodeUtf8
        (LBS.toStrict (renderStaticNotebook (TE.encodeUtf8 template) nb md))

renderDashboard :: Notebook -> Text -> Text
renderDashboard nb md =
    TE.decodeUtf8 (LBS.toStrict (renderStaticDashboard (TE.encodeUtf8 template) nb md))

nb1 :: Notebook
nb1 =
    Notebook
        "tut.md"
        [ Cell 1 ProseCell Haskell "# Title" [] Nothing False
        , Cell
            2
            CodeCell
            Haskell
            "putStrLn \"hi\""
            [OutputItem MimePlain "hi"]
            Nothing
            False
        ]

spec :: Spec
spec = describe "Sabela.Dashboard static notebook export" $ do
    it "flags the notebook render mode" $
        renderNotebook nb1 "md"
            `shouldSatisfy` T.isInfixOf "window.__SABELA_RENDER_MODE__ = \"notebook\""

    it "embeds the notebook JSON including cell source" $ do
        let out = renderNotebook nb1 "md"
        out `shouldSatisfy` T.isInfixOf "window.__SABELA_STATIC__"
        out `shouldSatisfy` T.isInfixOf "putStrLn"
    it "embeds the reassembled markdown for download" $ do
        let out = renderNotebook nb1 "# Title\n\n```haskell\nputStrLn x\n```\n"
        out `shouldSatisfy` T.isInfixOf "window.__SABELA_MARKDOWN__ ="
        out `shouldSatisfy` T.isInfixOf "haskell"
    it "escapes </script> in cell content so it cannot close the tag" $ do
        let evil = Notebook "x" [Cell 1 ProseCell Haskell "</script><b>x</b>" [] Nothing False]
            out = renderNotebook evil "md"
        out `shouldSatisfy` T.isInfixOf "<\\/script>"
        out `shouldSatisfy` T.isInfixOf "<\\/b>"

    it "escapes </script> in the embedded markdown too" $
        renderNotebook nb1 "before </script> after"
            `shouldSatisfy` T.isInfixOf "<\\/script>"

    it "leaves the plain dashboard render mode-free while embedding markdown" $ do
        let out = renderDashboard nb1 "# Title\n\n```haskell\nputStrLn \"hi\"\n```\n"
        out `shouldSatisfy` T.isInfixOf "window.__SABELA_STATIC__"
        out `shouldSatisfy` (not . T.isInfixOf "__SABELA_RENDER_MODE__")
        out `shouldSatisfy` T.isInfixOf "window.__SABELA_MARKDOWN__ ="

    it "derives .notebook.html download filenames cleanly" $ do
        notebookHtmlName "tut.md" `shouldBe` "tut.notebook.html"
        notebookHtmlName "examples/bluefin.md" `shouldBe` "bluefin.notebook.html"
        notebookHtmlName "Untitled" `shouldBe` "Untitled.notebook.html"
        notebookHtmlName "" `shouldBe` "notebook.html"

    it
        "preserves -- hide cells in static JSON and markdown for reader toggle and execution"
        $ do
            let hiddenNb =
                    Notebook
                        "setup.md"
                        [ Cell
                            1
                            CodeCell
                            Haskell
                            "-- hide\nxs = [1, 2, 3]"
                            [OutputItem MimePlain "ready"]
                            Nothing
                            False
                        , Cell 2 CodeCell Haskell "sum xs" [OutputItem MimePlain "6"] Nothing False
                        ]
                md = "```haskell\n-- hide\nxs = [1, 2, 3]\n```\n\n```haskell\nsum xs\n```\n"
                out = renderNotebook hiddenNb md
            out `shouldSatisfy` T.isInfixOf "-- hide\\nxs = [1, 2, 3]"
            out `shouldSatisfy` T.isInfixOf "ready"
            out `shouldSatisfy` T.isInfixOf "sum xs"

    it "treats -- hide (Haskell) and # hide (Python) toggles as non-executing edits" $ do
        let hsCell = Cell 1 CodeCell Haskell "x = 42" [OutputItem MimePlain "42"] Nothing False
            pyCell = Cell 2 CodeCell Python "x = 42" [OutputItem MimePlain "42"] Nothing False
            nb0 = Notebook "vis.md" [hsCell, pyCell]
        editRequiresRun hsCell "-- hide\nx = 42" `shouldBe` False
        editRequiresRun pyCell "# hide\nx = 42" `shouldBe` False
        editRequiresRun pyCell "# hide\nx = 99" `shouldBe` True
        let nb1' = updateCellSource 1 "-- hide\nx = 42" nb0
            nb2' = updateCellSource 2 "# hide\nx = 42" nb1'
        map cellDirty (nbCells nb2') `shouldBe` [False, False]
        map cellOutputs (nbCells nb2')
            `shouldBe` [[OutputItem MimePlain "42"], [OutputItem MimePlain "42"]]
