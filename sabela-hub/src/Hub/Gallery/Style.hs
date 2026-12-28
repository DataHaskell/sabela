{-# LANGUAGE OverloadedStrings #-}

module Hub.Gallery.Style (galleryCss) where

import Data.Text (Text)
import qualified Data.Text as T

{- | Layout helpers for the homepage notebook demo, card previews, and
collection reader on top of Bootstrap 5.
-}
galleryCss :: Text
galleryCss =
    T.concat
        [ "body:has(.reader-wrap){height:100vh;height:100dvh;overflow:hidden}"
        , ".reader-wrap{flex:1;min-width:0;display:flex;padding:.75rem}"
        , ".reader{flex:1;width:100%;border:1px solid var(--bs-border-color);border-radius:.375rem;background:#fff}"
        , ".item{display:flex;align-items:center;gap:1rem;padding:.75rem 1rem;border-top:1px solid var(--bs-border-color)}"
        , ".item:first-child{border-top:0}.item:hover{background:var(--bs-tertiary-bg)}"
        , ".what{flex:1;min-width:0}"
        , ".name{font-weight:600;color:var(--bs-body-color);text-decoration:none}.name:hover{color:var(--bs-primary)}"
        , ".num{width:1.5rem;flex-shrink:0;text-align:right;font-family:var(--font-mono);font-size:.75rem;color:var(--bs-secondary-color)}"
        , ".info{display:flex;flex-wrap:wrap;gap:0 .875rem;margin-top:.125rem;font-size:.75rem;color:var(--bs-secondary-color)}"
        , ".acts{display:flex;gap:.375rem;flex-shrink:0}"
        , ".sabela-eyebrow{color:var(--sabela-purple);letter-spacing:.06em;font-size:.75rem;font-weight:700;text-transform:uppercase}"
        , ".sabela-demo{border:1px solid var(--bs-border-color);border-radius:.75rem;background:var(--bs-body-bg);box-shadow:0 8px 28px rgba(15,23,42,.07);overflow:hidden}"
        , ":root[data-theme='dark'] .sabela-demo{box-shadow:0 8px 28px rgba(0,0,0,.35)}"
        , ".sabela-demo-bar{display:flex;align-items:center;justify-content:space-between;padding:.55rem .9rem;background:var(--bs-tertiary-bg);border-bottom:1px solid var(--bs-border-color);font-size:.75rem}"
        , ".sabela-demo-badge{display:inline-flex;align-items:center;gap:.35rem;padding:.15rem .5rem;border-radius:999px;background:var(--sabela-purple-soft);color:var(--sabela-purple);font-family:var(--font-mono);font-weight:500;font-size:.7rem}"
        , ".sabela-demo-dot{width:6px;height:6px;border-radius:50%;background:var(--sabela-purple)}"
        , ".sabela-cell{padding:.75rem .95rem;border-bottom:1px solid var(--bs-border-color);border-left:3px solid transparent;transition:border-color .18s ease,background-color .22s ease}"
        , ".sabela-cell:last-child{border-bottom:0}"
        , ".sabela-cell-dep.is-recomputing{border-left-color:var(--sabela-purple);background:var(--sabela-purple-soft)}"
        , ".sabela-code{margin:0;padding:0;font-family:var(--font-mono);font-size:.78rem;line-height:1.5;color:var(--bs-body-color);white-space:pre-wrap;overflow-x:auto}"
        , ".hk-kw{color:var(--sabela-purple);font-weight:500}.hk-fn{color:#1557b0}.hk-str{color:#0f766e}.hk-num{color:#b45309}"
        , ":root[data-theme='dark'] .hk-fn{color:#8ab4f8}:root[data-theme='dark'] .hk-str{color:#5eead4}:root[data-theme='dark'] .hk-num{color:#fbbf24}"
        , ".sabela-slider-row{display:flex;align-items:center;gap:.75rem;margin-top:.6rem;padding:.45rem .65rem;border-radius:.45rem;background:var(--bs-tertiary-bg);border:1px solid var(--bs-border-color)}"
        , ".sabela-slider-row input[type=range]{flex:1;accent-color:var(--sabela-purple);cursor:pointer}"
        , ".sabela-plot-wrap{margin-top:.6rem;padding:.5rem .6rem .35rem;border-radius:.5rem;background:var(--bs-tertiary-bg);border:1px solid var(--bs-border-color)}"
        , ".sabela-plot-meta{display:flex;justify-content:space-between;align-items:center;font-family:var(--font-mono);font-size:.7rem;color:var(--bs-secondary-color);margin-top:.25rem}"
        , ".card-preview{height:112px;border-bottom:1px solid var(--bs-border-color);background:var(--bs-tertiary-bg);display:flex;align-items:center;justify-content:center;padding:.5rem .75rem;overflow:hidden}"
        , ".card-preview svg{width:100%;height:100%;display:block}"
        , ".mode-card{border:1px solid var(--bs-border-color);border-radius:.65rem;background:var(--bs-body-bg);padding:1.25rem;height:100%;display:flex;flex-direction:column}"
        , ".mode-card-ghc{border-color:var(--sabela-purple)}"
        ]
