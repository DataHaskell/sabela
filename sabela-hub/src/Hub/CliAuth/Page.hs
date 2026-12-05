{-# LANGUAGE OverloadedStrings #-}

module Hub.CliAuth.Page (
    authorizePage,
    noticePage,
) where

import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Hub.Gallery.Chrome (htmlEscape)
import Hub.Theme (centred, htmlDocument, toolbar)
import Network.HTTP.Types
import Network.Wai (Response, responseLBS)

authorizePage :: Text -> Response
authorizePage csrf =
    securePage status200 $
        dialog "Authorize siza CLI" $
            T.concat
                [ "<h1>Authorize the siza CLI</h1>"
                , "<p>A terminal on your machine is asking to drive your notebook. "
                , "If you didn't start <code>siza login</code>, close this page \x2014 "
                , "do not enter a code someone else gave you.</p>"
                , "<p>To approve, type the code shown <strong>in your terminal</strong>:</p>"
                , "<input id=confirm autocomplete=off autocapitalize=characters "
                , "spellcheck=false placeholder='enter the code'>"
                , "<button class='btn primary' id=go disabled data-csrf=\""
                , htmlEscape csrf
                , "\">Approve access</button>"
                , "<p id=ok hidden>Approved \x2014 return to your terminal.</p>"
                , "<script>"
                , approveScript
                , "</script>"
                ]

noticePage :: Status -> Text -> Response
noticePage st msg =
    securePage
        st
        (dialog "siza CLI" ("<h1>siza CLI</h1><p>" <> htmlEscape msg <> "</p>"))

approveScript :: Text
approveScript =
    T.concat
        [ "var go=document.getElementById('go'),inp=document.getElementById('confirm');"
        , "inp.addEventListener('input',function(){go.disabled=inp.value.trim().length===0;});"
        , "go.addEventListener('click',async function(){"
        , "  var code=inp.value.trim().toUpperCase(); if(!code)return; go.disabled=true;"
        , "  var r=await fetch('/_hub/cli-auth/approve',{method:'POST',"
        , "    headers:{'content-type':'application/json'},"
        , "    body:JSON.stringify({userCode:code,csrf:go.dataset.csrf})});"
        , "  if(r.ok){document.getElementById('ok').hidden=false;go.hidden=true;inp.disabled=true;}"
        , "  else{go.disabled=false;alert('Authorization failed or expired. Re-run siza login.');}"
        , "});"
        ]

dialog :: Text -> Text -> Text
dialog title inner =
    htmlDocument (htmlEscape title) "" dialogCss $
        toolbar "" "" <> centred ("<div class=\"dialog\">" <> inner <> "</div>")

dialogCss :: Text
dialogCss =
    "#confirm{width:100%;height:2.5rem;margin-bottom:.625rem;text-align:center;"
        <> "font-family:var(--font-mono);font-size:1rem;letter-spacing:.1em}"
        <> "#go{width:100%;height:2.5rem}"
        <> "#ok{margin:0;color:var(--green);font-weight:700}"
        <> ".dialog p:has(+input){margin-bottom:.5rem}"

securePage :: Status -> Text -> Response
securePage st body =
    responseLBS
        st
        [ (hContentType, "text/html; charset=utf-8")
        , ("Cache-Control", "no-store")
        , ("X-Frame-Options", "DENY")
        , ("Content-Security-Policy", "frame-ancestors 'none'")
        ]
        (BL.fromStrict (TE.encodeUtf8 body))
