{-# LANGUAGE OverloadedStrings #-}

module Hub.Admin.Page (
    adminPage,
) where

import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Types (status200)
import Network.Wai (Response, responseLBS)

import Hub.Theme (htmlDocument, shell, toolbar)

adminPage :: Maybe Text -> Response
adminPage contact =
    responseLBS
        status200
        [ ("Content-Type", "text/html; charset=utf-8")
        , ("X-Frame-Options", "SAMEORIGIN")
        , ("Content-Security-Policy", "frame-ancestors 'self'")
        ]
        (BL.fromStrict (TE.encodeUtf8 (pageHtml (bannerFor contact))))

pageHtml :: Text -> Text
pageHtml banner =
    htmlDocument "Sabela gallery \8212 admin" "" adminCss $
        toolbar "Gallery curation" "<a class=\"btn\" href=\"/gallery\">View gallery</a>"
            <> shell
                ""
                ( T.unlines
                    [ "<header><h1>Gallery curation</h1>"
                    , "<span id=dangle class=badge hidden></span></header>"
                    , banner
                    , "<p class=sub>Email the author and get a yes <b>before</b> featuring."
                    , " Re-published notebooks lose their slug and must be re-linked.</p>"
                    , "<section><h2>Collections</h2>"
                    , "<form id=newcol><input name=title placeholder='Collection title' required>"
                    , "<input name=description placeholder='Description'>"
                    , "<button class='btn primary'>Create</button></form><div id=cols></div></section>"
                    , "<section><h2>Shares</h2><div id=shares class=card></div></section>"
                    ]
                )
            <> scriptTag

bannerFor :: Maybe Text -> Text
bannerFor (Just _) = ""
bannerFor Nothing =
    "<p class=warn>Conversion CTA disabled — set HUB_ADMIN_CONTACT.</p>"

adminCss :: Text
adminCss =
    "header{display:flex;align-items:center;gap:.625rem}"
        <> "section{margin-top:2rem}"
        <> ".badge{background:var(--red);color:#fff;border-radius:999px;padding:.125rem .625rem;font-size:.75rem;font-weight:700}"
        <> ".warn{margin-top:1rem;padding:.5rem .75rem;border:1px solid var(--red);border-radius:var(--radius-sm);color:var(--red)}"
        <> "#newcol{display:flex;flex-wrap:wrap;gap:.375rem;margin-top:.75rem}#newcol input{flex:1;min-width:12rem}"
        <> "#shares{overflow-x:auto}"
        <> "table{border-collapse:collapse;width:100%}"
        <> "th,td{border-top:1px solid var(--border);padding:.5rem .75rem;text-align:left;color:var(--fg-bright)}"
        <> "th{border-top:0;background:var(--bg-output);font-size:.75rem;color:var(--fg)}"
        <> "td input{margin-right:.375rem}"
        <> "td button{height:1.875rem;padding:0 .625rem;border:1px solid var(--border);border-radius:var(--radius-sm);background:var(--bg-cell);color:var(--fg);font:700 .75rem var(--font-sans);cursor:pointer}"
        <> "td button:hover{color:var(--accent);border-color:var(--accent);background:var(--accent-dim)}"
        <> ".on{color:var(--accent);font-weight:700}.dangling{color:var(--red)}"

scriptTag :: Text
scriptTag =
    "<script>\
    \const J=(u,m,b)=>fetch(u,{method:m||'GET',headers:b?{'Content-Type':'application/json'}:{},body:b?JSON.stringify(b):undefined}).then(r=>r.ok?r.json().catch(()=>({})):Promise.reject(r.status));\
    \function el(t,txt){const e=document.createElement(t);if(txt!=null)e.textContent=txt;return e}\
    \async function load(){const d=await J('/_hub/admin/shares');renderShares(d);renderDangle(d.dangling||[]);renderCols(d.shares||[])}\
    \function renderDangle(dl){const b=document.getElementById('dangle');if(dl.length){b.hidden=false;b.textContent=dl.length+' missing — re-link'}else b.hidden=true}\
    \function renderShares(d){const root=document.getElementById('shares');root.textContent='';const t=el('table');const hr=el('tr');['Title','Owner','Mode','Featured','Tags',''].forEach(h=>hr.appendChild(el('th',h)));t.appendChild(hr);\
    \(d.shares||[]).forEach(s=>{const tr=el('tr');tr.appendChild(el('td',s.title));tr.appendChild(el('td',s.owner));tr.appendChild(el('td',s.mode));const f=el('td',s.featured?'yes':'no');if(s.featured)f.className='on';tr.appendChild(f);\
    \const tg=el('td');const ti=el('input');ti.value=(s.tags||[]).join(',');ti.size=14;const tb=el('button','tags');tb.onclick=()=>J('/_hub/admin/tags/'+s.slug,'PUT',{tags:ti.value.split(',').map(x=>x.trim()).filter(Boolean)}).then(load).catch(e=>alert('tags: '+e));tg.appendChild(ti);tg.appendChild(tb);tr.appendChild(tg);\
    \const ac=el('td');const b=el('button',s.featured?'unfeature':'feature');b.onclick=()=>(s.featured?J('/_hub/admin/feature/'+s.slug,'DELETE'):J('/_hub/admin/feature','POST',{slug:s.slug})).then(load).catch(e=>alert(e));ac.appendChild(b);tr.appendChild(ac);t.appendChild(tr)});root.appendChild(t)}\
    \function renderCols(shares){const root=document.getElementById('cols');root.textContent='';}\
    \document.getElementById('newcol').onsubmit=e=>{e.preventDefault();const f=e.target;J('/_hub/admin/collection','POST',{title:f.title.value,description:f.description.value}).then(()=>{f.reset();load()}).catch(x=>alert(x))};\
    \load();\
    \</script>"
