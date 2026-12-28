{-# LANGUAGE OverloadedStrings #-}

module Hub.Gallery.SeedRender (
    inline,
    renderBody,
    page,
    decorateDashboard,
) where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T

import Hub.Brand (brandMark)
import Hub.Seo (encodeJsonLd)
import Hub.Seo.Schema (curatedSummary, shareJsonLd)
import Hub.Theme (htmlDocument, toolbar)

inline :: Text -> Text
inline =
    T.pack
        . codeSpans
        . boldSpans
        . links
        . images
        . T.unpack
        . escapeHtml

escapeHtml :: Text -> Text
escapeHtml =
    T.replace ">" "&gt;"
        . T.replace "<" "&lt;"
        . T.replace "&" "&amp;"

spanBetween :: Char -> Char -> Bool -> String -> Maybe (String, String)
spanBetween _ close nonEmpty s = case break (== close) s of
    (body, _ : rest)
        | nonEmpty && null body -> Nothing
        | otherwise -> Just (body, rest)
    (_, []) -> Nothing

images :: String -> String
images [] = []
images ('!' : '[' : rest)
    | Just (alt, r1) <- spanBetween '[' ']' False rest
    , '(' : r2 <- r1
    , Just (src, r3) <- spanBetween '(' ')' True r2 =
        "<img alt=\"" ++ alt ++ "\" src=\"" ++ src ++ "\">" ++ images r3
images (c : cs) = c : images cs

links :: String -> String
links [] = []
links ('[' : rest)
    | Just (txt, r1) <- spanBetween '[' ']' True rest
    , '(' : r2 <- r1
    , Just (href, r3) <- spanBetween '(' ')' True r2 =
        "<a href=\"" ++ href ++ "\">" ++ txt ++ "</a>" ++ links r3
links (c : cs) = c : links cs

boldSpans :: String -> String
boldSpans = delimited "**" "<strong>" "</strong>"

codeSpans :: String -> String
codeSpans = delimited "`" "<code>" "</code>"

delimited :: String -> String -> String -> String -> String
delimited delim openTag closeTag = go
  where
    go s = case stripPrefix' delim s of
        Just afterOpen -> case breakOn' delim afterOpen of
            Just (body, rest)
                | not (null body) -> openTag ++ body ++ closeTag ++ go rest
            _ -> head' s : go (tail' s)
        Nothing -> case s of
            [] -> []
            (c : cs) -> c : go cs
    head' (c : _) = c
    head' [] = ' '
    tail' (_ : cs) = cs
    tail' [] = []

stripPrefix' :: String -> String -> Maybe String
stripPrefix' [] s = Just s
stripPrefix' (p : ps) (c : cs) | p == c = stripPrefix' ps cs
stripPrefix' _ _ = Nothing

breakOn' :: String -> String -> Maybe (String, String)
breakOn' delim = go []
  where
    go _ [] = Nothing
    go acc s@(c : cs) = case stripPrefix' delim s of
        Just rest -> Just (reverse acc, rest)
        Nothing -> go (c : acc) cs

renderBody :: Text -> Text
renderBody md = T.intercalate "\n" (go (T.splitOn "\n" md))
  where
    go [] = []
    go (line : rest)
        | T.null (T.strip line) || isCellMarker line = go rest
        | "```" `T.isPrefixOf` line =
            codeBlock (T.toLower (T.strip (T.drop 3 line))) rest
        | ">" `T.isPrefixOf` line = quoteBlock (line : rest)
        | Just (lvl, txt) <- heading line =
            [headingHtml lvl txt | lvl > 1] ++ go rest
        | otherwise = paragraph (line : rest)

    codeBlock lang ls =
        let (buf, after) = break ("```" `T.isPrefixOf`) ls
            code = escapeHtml (T.intercalate "\n" buf)
            cls = if lang == "haskell" then "language-haskell" else "nohighlight"
         in ("<pre class=\"code\"><code class=\"" <> cls <> "\">" <> code <> "</code></pre>")
                : go (drop 1 after)

    quoteBlock ls =
        let (qs, after) = span (">" `T.isPrefixOf`) ls
            buf = map dequote qs
            firstNonBlank = headOr "" (filter (not . T.null . T.strip) buf)
            content = T.intercalate "\n" (filter (not . isComment) buf)
            block =
                if "scripths:mime text/html" `T.isInfixOf` firstNonBlank
                    then "<div class=\"out\">" <> content <> "</div>"
                    else "<pre class=\"out\">" <> escapeHtml content <> "</pre>"
         in [block | not (T.null (T.strip content))] ++ go after

    paragraph ls =
        let (para, after) = span isProse ls
         in ("<p>" <> inline (T.unwords para) <> "</p>") : go after

    isProse l =
        not (T.null (T.strip l))
            && not (any (`T.isPrefixOf` l) ["```", ">", "#"])
            && not (isCellMarker l)

dequote :: Text -> Text
dequote l = case T.uncons (T.drop 1 l) of
    Just (c, cs) | c == ' ' || c == '\t' -> cs
    _ -> T.drop 1 l

isComment :: Text -> Bool
isComment = T.isPrefixOf "<!--" . T.strip

isCellMarker :: Text -> Bool
isCellMarker l = "<!--" `T.isPrefixOf` s && "-->" `T.isSuffixOf` s
  where
    s = T.strip l

heading :: Text -> Maybe (Int, Text)
heading line
    | n >= 1 && n <= 6 && hasSpace = Just (n, T.dropWhile isSp afterHashes)
    | otherwise = Nothing
  where
    n = T.length (T.takeWhile (== '#') line)
    afterHashes = T.drop n line
    hasSpace = maybe False (isSp . fst) (T.uncons afterHashes)
    isSp c = c == ' ' || c == '\t'

headingHtml :: Int -> Text -> Text
headingHtml lvl txt =
    "<h" <> tlvl <> ">" <> inline txt <> "</h" <> tlvl <> ">"
  where
    tlvl = T.pack (show lvl)

headOr :: a -> [a] -> a
headOr d [] = d
headOr _ (x : _) = x

page :: Text -> Text -> Text -> Text -> Text
page title author slug body =
    htmlDocument (escapeHtml title) seedSeoHead pageCss $
        T.concat
            [ toolbar (escapeHtml title) actions
            , "<main class=\"doc\">\n<div class=\"page\">\n"
            , "<h1>" <> escapeHtml title <> "</h1>\n"
            , "<p class=\"byline\">by " <> escapeHtml author <> "</p>\n"
            , body
            , "\n</div>\n</main>\n"
            , pageScripts
            ]
  where
    desc =
        escapeAttr $
            fromMaybe
                ( "Interactive reactive Haskell notebook on Sabela: "
                    <> title
                    <> " by "
                    <> author
                    <> "."
                )
                (curatedSummary slug)
    escapeAttr = T.replace "\"" "&quot;" . escapeHtml
    seedSeoHead =
        T.concat
            [ "<meta name=\"description\" content=\"" <> desc <> "\">"
            , "<meta property=\"og:type\" content=\"article\">"
            , "<meta property=\"og:title\" content=\""
                <> escapeAttr title
                <> " \8212 Interactive Haskell Notebook | Sabela\">"
            , "<meta property=\"og:description\" content=\"" <> desc <> "\">"
            , "<link rel=\"alternate\" type=\"text/markdown\" href=\"/_hub/source/"
                <> slug
                <> "\">"
            , "<script type=\"application/ld+json\">"
                <> encodeJsonLd (shareJsonLd "" slug title (Just author) [])
                <> "</script>"
            ]
    actions =
        T.concat
            [ "<a class=\"btn\" href=\"/gallery\">Gallery</a>"
            , "<a class=\"btn\" href=\"/_hub/source/" <> slug <> "\">Download .md</a>"
            , "<button type=\"button\" class=\"btn\" onclick=\"window.sabelaToggleTheme&amp;&amp;sabelaToggleTheme()\">Theme</button>"
            , "<form method=\"post\" action=\"/_hub/fork/" <> slug <> "\">"
            , "<button class=\"btn primary\" type=\"submit\">Fork</button></form>"
            ]

pageScripts :: Text
pageScripts =
    T.concat
        [ "<script src=\"https://cdnjs.cloudflare.com/ajax/libs/highlight.js/11.9.0/highlight.min.js\"></script>\n"
        , "<script src=\"https://cdnjs.cloudflare.com/ajax/libs/highlight.js/11.9.0/languages/haskell.min.js\"></script>\n"
        , "<script>hljs.highlightAll();</script>\n"
        ]

pageCss :: Text
pageCss =
    T.concat
        [ ".toolbar{position:sticky;top:0;z-index:100}"
        , ".page{max-width:53.75rem;padding:2rem 1.5rem 3rem;font-size:.875rem;line-height:1.55;color:var(--fg-bright)}"
        , "h1{font-size:1.75rem;font-weight:500;line-height:1.25;margin-bottom:.375rem}"
        , "h2{font-size:1.375rem;font-weight:500;line-height:1.25;margin:1.75rem 0 .5rem}"
        , "h3{font-size:1.125rem;font-weight:500;line-height:1.25;margin:1.5rem 0 .375rem}"
        , ".byline{font-size:.8125rem;color:var(--fg-dim);margin:.25rem 0 1.5rem}"
        , "p{margin:.75rem 0}"
        , "blockquote{border-left:2px solid var(--accent);padding:.5rem 1rem;color:var(--fg-dim);margin:.75rem 0}"
        , "code{font-size:.875rem;background:var(--bg-output);border-radius:.25rem;padding:2px .375rem}"
        , "pre.code{margin:1rem 0 .5rem;background:var(--bg-cell);border:1px solid var(--border);border-radius:var(--radius);box-shadow:var(--shadow-soft);padding:.875rem 1rem;overflow:auto}"
        , "pre.code code,pre.code code.hljs{background:transparent;padding:0;font-size:.8125rem;line-height:1.65}"
        , ".out{margin:.5rem 0 1.25rem;padding:.75rem 1rem;background:var(--bg-cell);border:1px solid var(--border);border-radius:var(--radius);box-shadow:var(--shadow-soft);overflow:auto}"
        , "pre.out{font-family:var(--font-mono);font-size:.8125rem;white-space:pre-wrap}"
        , "table{border-collapse:collapse;width:100%;margin:.875rem 0;border:1px solid var(--border);border-radius:var(--radius);overflow:hidden;font-size:.875rem;background:var(--bg-cell)}"
        , "th,td{padding:.625rem .875rem;text-align:left;border-bottom:1px solid var(--border);font-variant-numeric:tabular-nums}"
        , "tr:last-child td{border-bottom:none}"
        , "th{background:var(--bg-output);color:var(--fg-bright);font-weight:500;font-size:.8125rem}"
        , "tr:nth-child(even) td{background:var(--bg-output)}"
        , "img{max-width:100%}"
        , ".hljs{color:var(--fg-bright)}"
        , ".hljs-comment,.hljs-quote{color:var(--syn-comment)}"
        , ".hljs-keyword,.hljs-meta{color:var(--syn-keyword)}"
        , ".hljs-string{color:var(--syn-string)}"
        , ".hljs-number,.hljs-literal{color:var(--syn-number)}"
        , ".hljs-title,.hljs-type,.hljs-built_in{color:var(--syn-function)}"
        ]

{- | Inject the unified Hub brand link and Gallery / Download / Fork toolbar
actions into a static dashboard export so it matches 'Hub.Theme.toolbar'.
-}
decorateDashboard :: Text -> Text -> Text
decorateDashboard slug html
    | "class=\"db-brand\"" `T.isInfixOf` html = html
    | otherwise = withFork
  where
    mark = "<a class=\"db-brand\" href=\"/gallery\">" <> brandMark <> "Sabela</a>"
    withMark =
        replaceFirst
            "<h1 id=\"dashboard-title\""
            (mark <> "<h1 id=\"dashboard-title\"")
            html
    hubLinks =
        "<a href=\"/gallery\">Gallery</a>"
            <> "<a href=\"/_hub/source/"
            <> slug
            <> "\">Download .md</a>"
    withLinks =
        replaceFirst
            "<div class=\"header-actions\" id=\"header-actions\">"
            ("<div class=\"header-actions\" id=\"header-actions\">" <> hubLinks)
            withMark
    forkForm =
        "<form method=\"post\" action=\"/_hub/fork/"
            <> slug
            <> "\"><button class=\"btn-primary\" type=\"submit\">Fork</button></form>"
    themeBtn = "aria-label=\"Choose a theme\">Theme</button>"
    withFork =
        replaceFirst
            themeBtn
            (themeBtn <> forkForm)
            withLinks

replaceFirst :: Text -> Text -> Text -> Text
replaceFirst needle repl hay
    | T.null rest = hay
    | otherwise = before <> repl <> T.drop (T.length needle) rest
  where
    (before, rest) = T.breakOn needle hay
