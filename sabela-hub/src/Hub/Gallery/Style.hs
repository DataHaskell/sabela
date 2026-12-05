{-# LANGUAGE OverloadedStrings #-}

module Hub.Gallery.Style (galleryCss) where

import Data.Text (Text)

{- | What the public gallery adds to "Hub.Theme": the notebook listing and
the full-height collection reader.
-}
galleryCss :: Text
galleryCss =
    "body:has(.reader-wrap){height:100vh;height:100dvh;overflow:hidden}"
        <> ".wrap{max-width:68rem;margin:0 auto;padding:0 1.5rem}"
        -- Homepage hero
        <> ".hero{background:var(--bg-panel);border-bottom:1px solid var(--border);padding:clamp(2.25rem,5vw,3.75rem) 0 clamp(2rem,4vw,3rem)}"
        <> ".kicker{display:inline-block;padding:.2rem .625rem;border-radius:999px;background:var(--accent-dim);color:var(--accent);font-family:var(--font-mono);font-size:.75rem;font-weight:600;margin-bottom:1rem}"
        <> ".hero h1{font-size:clamp(1.85rem,4vw,2.625rem);font-weight:900;line-height:1.15;letter-spacing:-.02em;max-width:38rem;color:var(--fg-bright)}"
        <> ".lead{margin-top:.875rem;font-size:1.0625rem;line-height:1.6;max-width:42rem;color:var(--fg)}"
        <> ".hero-cta{display:flex;flex-wrap:wrap;gap:.625rem;margin-top:1.5rem}"
        <> ".btn.lg{height:2.5rem;padding:0 1.125rem;font-size:.875rem;border-radius:var(--radius-sm)}"
        <> ".pillars{display:grid;grid-template-columns:repeat(3,minmax(0,1fr));gap:1rem;margin-top:2.25rem;padding-top:1.75rem;border-top:1px solid var(--border)}"
        <> ".pillar h3{font-size:.875rem;font-weight:700;color:var(--fg-bright);margin-bottom:.25rem}"
        <> ".pillar p{font-size:.8125rem;line-height:1.5;color:var(--fg-dim)}"
        -- Gallery section + tag chips + cards
        <> ".gallery-section{flex:1;padding:2.25rem 0 3.5rem}"
        <> ".section-head h2{font-size:1.25rem;font-weight:700;color:var(--fg-bright)}"
        <> ".chips{display:flex;flex-wrap:wrap;gap:.375rem;margin:1.25rem 0 1.5rem}"
        <> ".chip{display:inline-flex;align-items:center;height:1.875rem;padding:0 .75rem;border:1px solid var(--border);border-radius:999px;background:var(--bg-cell);color:var(--fg);font-family:var(--font-mono);font-size:.75rem}"
        <> ".chip:hover{border-color:var(--accent);color:var(--accent);background:var(--accent-dim)}"
        <> ".chip.active{background:var(--accent);border-color:var(--accent);color:#fff}"
        <> ".grid{display:grid;grid-template-columns:repeat(auto-fill,minmax(19rem,1fr));gap:1rem}"
        <> ".gcard{display:flex;flex-direction:column;gap:.5rem;padding:1.25rem;background:var(--bg-cell);border:1px solid var(--border);border-radius:var(--radius);box-shadow:var(--shadow-soft);transition:border-color .15s ease,box-shadow .15s ease}"
        <> ".gcard:hover{border-color:var(--accent)}"
        <> ".gcard.spotlight{grid-column:1/-1;background:var(--bg-panel);border-left:3px solid var(--accent);padding:1.5rem}"
        <> ".gcard-top{display:flex;align-items:center;justify-content:space-between;gap:.5rem}"
        <> ".badge{display:inline-flex;align-items:center;padding:.125rem .5rem;border-radius:999px;background:var(--accent-dim);color:var(--accent);font-family:var(--font-mono);font-size:.6875rem;font-weight:600}"
        <> ".gcard-meta{font-family:var(--font-mono);font-size:.75rem;color:var(--fg-dim)}"
        <> ".gcard h3{font-size:1.0625rem;font-weight:700;line-height:1.3;color:var(--fg-bright)}"
        <> ".gcard.spotlight h3{font-size:1.3125rem}"
        <> ".gcard h3 a{color:inherit}.gcard h3 a:hover{color:var(--accent)}"
        <> ".gcard-desc{font-size:.875rem;line-height:1.5;color:var(--fg)}"
        <> ".gcard-by{font-family:var(--font-mono);font-size:.75rem;color:var(--fg-dim)}"
        <> ".gcard-tags{display:flex;flex-wrap:wrap;gap:.5rem;font-family:var(--font-mono);font-size:.75rem}"
        <> ".gcard-tags a{color:var(--fg-dim)}.gcard-tags a:hover{color:var(--accent)}"
        <> ".gcard-foot{display:flex;flex-wrap:wrap;align-items:center;gap:.375rem;margin-top:auto;padding-top:.75rem;border-top:1px solid var(--border)}"
        -- Collection listing + reader
        <> ".item{display:flex;align-items:center;gap:1rem;padding:.75rem 1rem;border-top:1px solid var(--border)}"
        <> ".item:first-child{border-top:0}.item:hover{background:var(--accent-dim)}"
        <> ".what{flex:1;min-width:0}"
        <> ".name{font-size:.9375rem;font-weight:700;color:var(--fg-bright)}.name:hover{color:var(--accent)}"
        <> ".num{width:1.5rem;flex-shrink:0;text-align:right;font-family:var(--font-mono);font-size:.75rem;color:var(--fg-dim)}"
        <> ".info{display:flex;flex-wrap:wrap;gap:0 .875rem;margin-top:.125rem;font-size:.75rem;color:var(--fg-dim)}"
        <> ".info a{color:var(--fg-dim)}.info a:hover{color:var(--accent)}"
        <> ".acts{display:flex;gap:.25rem;flex-shrink:0}"
        <> ".empty{padding:2rem 1rem;text-align:center;color:var(--fg-dim)}"
        <> ".reader-wrap{flex:1;min-width:0;display:flex;padding:.75rem}"
        <> ".reader{flex:1;width:100%;border:1px solid var(--border);border-radius:var(--radius);background:#fff;box-shadow:var(--shadow-soft)}"
        <> "@media (max-width:48em){.pillars{grid-template-columns:1fr}.wrap{padding:0 1rem}}"
        <> "@media (max-width:40em){.item{flex-wrap:wrap}.what{flex-basis:100%}.item:has(.num){flex-wrap:nowrap}.item:has(.num) .what{flex-basis:0}.reader-wrap{padding:0}.reader{border:0;border-radius:0}}"
