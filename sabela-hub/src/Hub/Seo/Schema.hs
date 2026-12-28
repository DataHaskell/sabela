{-# LANGUAGE OverloadedStrings #-}

{- | Schema.org JSON-LD builders for Sabela's landing page, browser Haskell
playground, notebook collections, and individual shared notebooks.
-}
module Hub.Seo.Schema (
    landingFaqs,
    curatedSummary,
    itemSummary,
    landingJsonLd,
    playgroundJsonLd,
    collectionJsonLd,
    shareJsonLd,
) where

import Data.Aeson (Value, object, (.=))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T

import Hub.Gallery.Store (CollectionView (..), GalleryItem (..))
import Hub.Share (Share (..))

landingFaqs :: [(Text, Text)]
landingFaqs =
    [
        ( "How does reactivity work?"
        , "Sabela parses each Haskell cell with ghc-lib-parser to build a dependency graph (similar to Pluto.jl or Marimo). When you change a binding or move a widget, downstream cells re-run in topological order. Notebooks are stored as plain Markdown (.md) files."
        )
    ,
        ( "What is the browser playground running?"
        , "The playground (/playground) runs MicroHs compiled to WebAssembly directly in your browser tab. It starts quickly with no install, though it only includes a subset of packages. For full Hackage packages or Python, use a GHC sandbox or run Sabela locally."
        )
    ,
        ( "What plotting options are supported?"
        , "Cells can output SVG, HTML, Vega-Lite, LaTeX, sortable data grids, and lasso-selectable scatter plots. If you are running a GHC kernel, you can also pass values into inline Python cells and plot with Matplotlib."
        )
    ,
        ( "How do dependencies and data science libraries work?"
        , "Add a -- cabal: build-depends: line to a cell and Sabela installs those packages into a temporary package environment for the session. It works with DataHaskell's dataframe library, Hasktorch, and inline Python."
        )
    ]

curatedSummary :: Text -> Maybe Text
curatedSummary slug = case slug of
    "ca1f0001" ->
        Just
            "California housing walkthrough: exploratory analysis with typed DataFrames, feature engineering, and linear regression in Hasktorch."
    "1a150001" ->
        Just
            "Iris dataset exploration and a simple rule classifier running in MicroHs WebAssembly with a lasso scatter plot and threshold slider."
    "f0070001" ->
        Just
            "Comparing football strikers with z-score normalization, typed DataFrame queries, and interactive widgets."
    "f12a0001" ->
        Just
            "Functional reactive programming (FRP) examples with SVG animations running in the browser."
    "c0de0001" ->
        Just
            "Using typed Haskell DataFrames alongside inline Python and Matplotlib through Sabela's variable bridge."
    "b1ef0001" ->
        Just
            "Working through Bluefin's value-level effect handles in a reactive notebook."
    "c56a0001" ->
        Just
            "Constructive solid geometry (CSG) and 3D models in Haskell using Waterfall CAD."
    "ba510001" ->
        Just
            "Short introduction to reactive cell dependencies in the browser playground."
    _
        | "1ea4" `T.isPrefixOf` slug && slug /= "1ea40000" ->
            Just
                "Runnable chapter from Learn You a Haskell for Great Good, compiled in the browser with MicroHs."
        | otherwise -> Nothing

itemSummary :: GalleryItem -> Text
itemSummary (GItemCollection cv) = cvDescription cv
itemSummary (GItemShare s _ _) =
    fromMaybe
        "Interactive reactive Haskell notebook in plain Markdown."
        (curatedSummary (shareSlug s))

landingJsonLd :: Text -> Text -> [(Text, Text, Text)] -> Value
landingJsonLd origin repoUrl items =
    object
        [ "@context" .= ("https://schema.org" :: Text)
        , "@graph" .= [softwareNode, itemListNode, faqNode]
        ]
  where
    softwareNode =
        object
            [ "@type" .= ("SoftwareApplication" :: Text)
            , "name" .= ("Sabela" :: Text)
            , "alternateName"
                .= ("Sabela Reactive Haskell Notebooks & Playground" :: Text)
            , "url" .= (origin <> "/")
            , "applicationCategory" .= ("DeveloperApplication" :: Text)
            , "operatingSystem"
                .= ("Web Browser (WebAssembly), Linux, macOS, Windows" :: Text)
            , "description"
                .= ( "Open-source reactive notebook environment and in-browser WebAssembly playground "
                        <> "for interactive Haskell, plotting, DataFrames, and data science." ::
                        Text
                   )
            , "keywords"
                .= ( "reactive notebooks, haskell playground, interactive haskell, "
                        <> "haskell plotting, data science haskell, dataframe, hasktorch, wasm haskell" ::
                        Text
                   )
            , "license" .= ("https://opensource.org/licenses/MIT" :: Text)
            , "codeRepository" .= repoUrl
            , "isAccessibleForFree" .= True
            , "offers"
                .= object
                    [ "@type" .= ("Offer" :: Text)
                    , "price" .= ("0" :: Text)
                    , "priceCurrency" .= ("USD" :: Text)
                    ]
            , "publisher"
                .= object
                    [ "@type" .= ("Organization" :: Text)
                    , "name" .= ("DataHaskell" :: Text)
                    , "url" .= ("https://www.datahaskell.org/" :: Text)
                    ]
            ]
    itemListNode =
        object
            [ "@type" .= ("ItemList" :: Text)
            , "name" .= ("Interactive Haskell & Data Science Notebooks" :: Text)
            , "itemListElement"
                .= [ object
                        [ "@type" .= ("ListItem" :: Text)
                        , "position" .= pos
                        , "name" .= title
                        , "description" .= desc
                        , "url" .= (origin <> rel)
                        ]
                   | (pos, (title, rel, desc)) <- zip ([1 ..] :: [Int]) items
                   ]
            ]
    faqNode =
        object
            [ "@type" .= ("FAQPage" :: Text)
            , "mainEntity"
                .= [ object
                        [ "@type" .= ("Question" :: Text)
                        , "name" .= q
                        , "acceptedAnswer"
                            .= object
                                [ "@type" .= ("Answer" :: Text)
                                , "text" .= a
                                ]
                        ]
                   | (q, a) <- landingFaqs
                   ]
            ]

playgroundJsonLd :: Text -> Text -> Value
playgroundJsonLd origin repoUrl =
    object
        [ "@context" .= ("https://schema.org" :: Text)
        , "@type" .= ("WebApplication" :: Text)
        , "name" .= ("Sabela Haskell Playground" :: Text)
        , "url" .= (origin <> "/playground")
        , "applicationCategory" .= ("DeveloperApplication" :: Text)
        , "operatingSystem" .= ("Any (WebAssembly in-browser)" :: Text)
        , "browserRequirements" .= ("Requires JavaScript and WebAssembly" :: Text)
        , "description"
            .= ( "Zero-install interactive Haskell playground in your browser. "
                    <> "Write reactive Haskell cells, interactive widgets, SVG plots, and animations." ::
                    Text
               )
        , "codeRepository" .= repoUrl
        , "isAccessibleForFree" .= True
        ]

collectionJsonLd :: Text -> CollectionView -> Value
collectionJsonLd origin cv =
    object
        [ "@context" .= ("https://schema.org" :: Text)
        , "@type" .= ("Course" :: Text)
        , "name" .= cvTitle cv
        , "description" .= cvDescription cv
        , "url" .= (origin <> "/c/" <> cvCid cv)
        , "inLanguage" .= ("en" :: Text)
        , "educationalUse" .= ("Interactive Haskell Tutorial" :: Text)
        , "hasPart"
            .= [ object
                    [ "@type" .= ("LearningResource" :: Text)
                    , "position" .= pos
                    , "name" .= shareTitle s
                    , "url" .= (origin <> "/s/" <> shareSlug s)
                    ]
               | (pos, s) <- zip ([1 ..] :: [Int]) (cvMembers cv)
               ]
        ]

shareJsonLd :: Text -> Text -> Text -> Maybe Text -> [Text] -> Value
shareJsonLd origin slug title mAuthor tags =
    object
        [ "@context" .= ("https://schema.org" :: Text)
        , "@type" .= ("TechArticle" :: Text)
        , "headline" .= title
        , "description" .= desc
        , "url" .= (origin <> "/s/" <> slug)
        , "programmingLanguage" .= ("Haskell" :: Text)
        , "author"
            .= object
                [ "@type" .= ("Person" :: Text)
                , "name" .= fromMaybe "DataHaskell" mAuthor
                ]
        , "keywords"
            .= T.intercalate
                ", "
                (if null tags then ["haskell", "reactive notebook"] else tags)
        , "encoding"
            .= object
                [ "@type" .= ("MediaObject" :: Text)
                , "contentUrl" .= (origin <> "/_hub/source/" <> slug)
                , "encodingFormat" .= ("text/markdown" :: Text)
                ]
        ]
  where
    desc =
        fromMaybe
            ("Interactive reactive Haskell notebook on Sabela: " <> title <> ".")
            (curatedSummary slug)
