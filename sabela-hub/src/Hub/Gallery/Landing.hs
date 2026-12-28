{-# LANGUAGE OverloadedStrings #-}

{- | Landing-page hero with live interactive notebook demo, concise capability
cards, execution-mode comparison, and FAQ section for the Sabela homepage.
-}
module Hub.Gallery.Landing (
    heroSection,
    pillarsSection,
    modesSection,
    faqSection,
) where

import Data.Text (Text)
import qualified Data.Text as T

import Hub.Seo (htmlAttrEscape)
import Hub.Seo.Schema (landingFaqs)

heroSection :: Text
heroSection =
    "<section class=\"bg-body border-bottom py-5\"><div class=\"container-lg\">"
        <> "<div class=\"row align-items-center g-4 g-lg-5\">"
        <> "<div class=\"col-12 col-lg-6\">"
        <> "<p class=\"sabela-eyebrow mb-2\">DataHaskell</p>"
        <> "<h1 class=\"display-6 fw-bold mb-3\" style=\"letter-spacing:-.02em\">Reactive notebooks for Haskell.</h1>"
        <> "<p class=\"lead fs-6 text-body-secondary mb-4\" style=\"max-width:34rem\">"
        <> "A reactive notebook that keeps your notebook reproducible. "
        <> "Create compelling interactive artifacts to either help you build your own understanding of code or share it out as an app with collaborators."
        <> "</p>"
        <> "<div class=\"d-flex flex-wrap align-items-center gap-2 mb-3\">"
        <> "<a class=\"btn btn-primary px-3 py-2\" href=\"/playground\">Open playground</a>"
        <> "<a class=\"btn btn-outline-dark px-3 py-2\" href=\"#gallery\">Browse examples</a>"
        <> "</div>"
        <> "<p class=\"small text-body-secondary mb-0\">The playground runs in your browser via WebAssembly.</p>"
        <> "</div>"
        <> "<div class=\"col-12 col-lg-6\">"
        <> heroDemoNotebook
        <> "</div>"
        <> "</div></div></section>"

heroDemoNotebook :: Text
heroDemoNotebook =
    "<div class=\"sabela-demo\" aria-label=\"Interactive reactive Haskell notebook preview\">"
        <> "<div class=\"sabela-demo-bar\">"
        <> "<span class=\"font-monospace fw-medium text-body\">wave.md</span>"
        <> "<span class=\"sabela-demo-badge\"><span class=\"sabela-demo-dot\"></span>reactive</span>"
        <> "</div>"
        <> "<div class=\"sabela-cell\">"
        <> "<pre class=\"sabela-code\">freq <span class=\"hk-kw\">&lt;-</span> <span class=\"hk-fn\">mkWidget</span> (<span class=\"hk-fn\">slider</span> <span class=\"hk-str\">\"freq\"</span> <span class=\"hk-num\">3</span> <span class=\"hk-num\">1</span> <span class=\"hk-num\">8</span>)</pre>"
        <> "<div class=\"sabela-slider-row\">"
        <> "<label class=\"small font-monospace fw-medium mb-0\" for=\"sabela-hero-freq\">freq</label>"
        <> "<input id=\"sabela-hero-freq\" type=\"range\" min=\"1\" max=\"8\" step=\"0.5\" value=\"3\" aria-label=\"Wave frequency\">"
        <> "<span id=\"sabela-hero-val\" class=\"small font-monospace fw-semibold\" style=\"min-width:2.5rem;text-align:right\">3.0</span>"
        <> "</div>"
        <> "</div>"
        <> "<div id=\"sabela-hero-dep\" class=\"sabela-cell sabela-cell-dep\">"
        <> "<pre class=\"sabela-code\">ys = [ <span class=\"hk-fn\">sin</span> (freq * x) * <span class=\"hk-fn\">exp</span> (<span class=\"hk-num\">-0.18</span> * x) | x <span class=\"hk-kw\">&lt;-</span> [<span class=\"hk-num\">0</span>, <span class=\"hk-num\">0.05</span> .. <span class=\"hk-num\">6</span>] ]\n<span class=\"hk-fn\">plotLine</span> ys</pre>"
        <> "<div class=\"sabela-plot-wrap\">"
        <> "<svg id=\"sabela-hero-svg\" viewBox=\"0 0 360 112\" role=\"img\" aria-label=\"Damped sine wave updated by frequency slider\" style=\"width:100%;height:112px;display:block\">"
        <> "<line x1=\"10\" y1=\"56\" x2=\"350\" y2=\"56\" stroke=\"currentColor\" stroke-opacity=\"0.16\" stroke-dasharray=\"3 3\"/>"
        <> "<line x1=\"10\" y1=\"14\" x2=\"350\" y2=\"14\" stroke=\"currentColor\" stroke-opacity=\"0.08\"/>"
        <> "<line x1=\"10\" y1=\"98\" x2=\"350\" y2=\"98\" stroke=\"currentColor\" stroke-opacity=\"0.08\"/>"
        <> "<path id=\"sabela-hero-area\" fill=\"#5a287f\" fill-opacity=\"0.10\" d=\"\"/>"
        <> "<path id=\"sabela-hero-curve\" fill=\"none\" stroke=\"#1a73e8\" stroke-width=\"2.2\" stroke-linecap=\"round\" stroke-linejoin=\"round\" d=\"\"/>"
        <> "</svg>"
        <> "<div class=\"sabela-plot-meta\">"
        <> "<span id=\"sabela-hero-stats\">peak = 0.91 \183 zeros = 5</span>"
        <> "<span>depends on <code>freq</code></span>"
        <> "</div>"
        <> "</div>"
        <> "</div>"
        <> "</div>"
        <> heroDemoScript

heroDemoScript :: Text
heroDemoScript =
    "<script defer src=\"/_hub/assets/hero-demo.js\"></script>"

pillarsSection :: Text
pillarsSection =
    "<section class=\"bg-body-tertiary border-top border-bottom py-5\" aria-label=\"How it works\">"
        <> "<div class=\"container-lg\">"
        <> "<div class=\"mb-4\">"
        <> "<h2 class=\"h4 fw-bold mb-0\">How it works</h2>"
        <> "</div>"
        <> "<div class=\"row g-3\">"
        <> T.concat (map pillarCard pillars)
        <> "</div></div></section>"
  where
    pillars =
        [
            ( "Reactive cells"
            , "Sabela parses your cells and tracks which bindings depend on which. Edit a definition or move a slider, and downstream cells re-run in order."
            )
        ,
            ( "Haskell Playground"
            , "Run Haskell in the browser with MicroHs compiled to WebAssembly. Useful for quick experiments and sharing runnable notebooks without installing GHC."
            )
        ,
            ( "Plotting & Visualization"
            , "Render SVG plots, Vega-Lite charts, interactive tables, and lasso-selectable scatter plots directly from Haskell."
            )
        ,
            ( "Data Science in Haskell"
            , "Work with typed DataFrames, inline Python when you need it, and plain Markdown notebooks that diff cleanly in Git."
            )
        ]
    pillarCard (heading, body) =
        "<div class=\"col-12 col-sm-6 col-lg-3\">"
            <> "<div class=\"card h-100 border-0 shadow-sm\"><div class=\"card-body\">"
            <> "<h3 class=\"h6 fw-bold mb-2\">"
            <> htmlAttrEscape heading
            <> "</h3>"
            <> "<p class=\"small text-body-secondary mb-0\">"
            <> htmlAttrEscape body
            <> "</p></div></div></div>"

modesSection :: Text
modesSection =
    "<section class=\"bg-body py-5\" aria-label=\"Execution environments\">"
        <> "<div class=\"container-lg\">"
        <> "<div class=\"mb-4\">"
        <> "<h2 class=\"h4 fw-bold mb-1\">Two ways to run</h2>"
        <> "<p class=\"text-body-secondary small mb-0\">The browser playground opens quickly, but WebAssembly only ships a subset of packages. Switch to a GHC sandbox when you need Hackage or Python.</p>"
        <> "</div>"
        <> "<div class=\"row g-3\">"
        <> "<div class=\"col-12 col-md-6\"><div class=\"mode-card\">"
        <> "<div class=\"d-flex justify-content-between align-items-center mb-2\">"
        <> "<h3 class=\"h5 fw-bold mb-0\">Browser playground</h3>"
        <> "<span class=\"badge text-bg-secondary\">WebAssembly</span>"
        <> "</div>"
        <> "<p class=\"small text-body-secondary mb-3\">Runs MicroHs in your browser tab with no server container.</p>"
        <> "<ul class=\"small text-body-secondary ps-3 mb-4 flex-grow-1\">"
        <> "<li>Reactive cells, sliders, and interactive plots</li>"
        <> "<li>Built-in DataFrames and SVG output</li>"
        <> "<li>Limited to bundled packages (no arbitrary Hackage)</li>"
        <> "</ul>"
        <> "<div><a class=\"btn btn-sm btn-primary\" href=\"/playground\">Open playground</a></div>"
        <> "</div></div>"
        <> "<div class=\"col-12 col-md-6\"><div class=\"mode-card mode-card-ghc\">"
        <> "<div class=\"d-flex justify-content-between align-items-center mb-2\">"
        <> "<h3 class=\"h5 fw-bold mb-0\">GHC sandbox</h3>"
        <> "<span class=\"sabela-demo-badge\">GHC + Python</span>"
        <> "</div>"
        <> "<p class=\"small text-body-secondary mb-3\">Runs a real GHCi session inside a container.</p>"
        <> "<ul class=\"small text-body-secondary ps-3 mb-4 flex-grow-1\">"
        <> "<li>Pull Hackage packages inline with <code>-- cabal:</code></li>"
        <> "<li>Inline Python and Matplotlib over a shared variable bridge</li>"
        <> "<li>Sign in to fork notebooks and keep files between sessions</li>"
        <> "</ul>"
        <> "<div class=\"d-flex flex-wrap gap-2\">"
        <> "<form method=\"post\" action=\"/_hub/try\" class=\"m-0 d-inline-flex\">"
        <> "<button type=\"submit\" class=\"btn btn-sm btn-dark\">Try GHC kernel</button>"
        <> "</form>"
        <> "<a class=\"btn btn-sm btn-outline-dark\" href=\"/_hub/login\">Sign in</a>"
        <> "</div>"
        <> "</div></div>"
        <> "</div></div></section>"

faqSection :: Text -> Text
faqSection repoUrl =
    "<section class=\"border-top bg-body-tertiary py-5\" aria-labelledby=\"faq-heading\">"
        <> "<div class=\"container-lg\">"
        <> "<div class=\"row g-4\">"
        <> "<div class=\"col-12 col-lg-5\">"
        <> "<h2 id=\"faq-heading\" class=\"h4 fw-bold mb-2\">Run it locally</h2>"
        <> "<p class=\"text-body-secondary small mb-3\">"
        <> "Sabela builds into a single binary and edits normal Markdown files on disk."
        <> "</p>"
        <> "<pre class=\"p-3 rounded border bg-body small mb-2\"><code>git clone "
        <> htmlAttrEscape repoUrl
        <> "\ncd sabela\ncabal update &amp;&amp; cabal run</code></pre>"
        <> "<p class=\"small text-body-secondary mb-0\">"
        <> "Machine-readable docs: <a href=\"/llms.txt\"><code>/llms.txt</code></a> "
        <> "and <a href=\"/llms-full.txt\"><code>/llms-full.txt</code></a>."
        <> "</p>"
        <> "</div>"
        <> "<div class=\"col-12 col-lg-7\"><div class=\"d-flex flex-column gap-3\">"
        <> T.concat (map faqCard landingFaqs)
        <> "</div></div>"
        <> "</div></div></section>"
  where
    faqCard (q, a) =
        "<div class=\"card shadow-sm\"><div class=\"card-body\">"
            <> "<h3 class=\"h6 fw-bold mb-1\">"
            <> htmlAttrEscape q
            <> "</h3>"
            <> "<p class=\"small text-body-secondary mb-0\">"
            <> htmlAttrEscape a
            <> "</p></div></div>"
