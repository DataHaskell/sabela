{- | Compile-time checked, context-typed quasiquoters for HTML5 ('htm' / 'html'),
JavaScript ('js'), and CSS ('css').
-}
module Sabela.Notebook.Quote (
    htm,
    html,
    js,
    css,
) where

import qualified Language.Haskell.TH as TH
import Language.Haskell.TH.Quote (QuasiQuoter (..))
import Sabela.Notebook.Quote.Css (quoteCssExp)
import Sabela.Notebook.Quote.Html (quoteHtmlExp)
import Sabela.Notebook.Quote.Interpolate (Pos (..))
import Sabela.Notebook.Quote.Js (quoteJsExp)

-- | Compile-time checked HTML5 quasiquoter producing 'Sabela.Notebook.Markup.Html'.
htm :: QuasiQuoter
htm = expQuoter "htm" quoteHtmlExp

-- | Alias of 'htm' for qualified imports (e.g. @[Q.html| ... |]@).
html :: QuasiQuoter
html = htm

-- | Compile-time checked JavaScript quasiquoter producing 'Sabela.Notebook.Markup.Js'.
js :: QuasiQuoter
js = expQuoter "js" quoteJsExp

-- | Compile-time checked CSS quasiquoter producing 'Sabela.Notebook.Markup.Css'.
css :: QuasiQuoter
css = expQuoter "css" quoteCssExp

expQuoter :: String -> (Pos -> String -> TH.Q TH.Exp) -> QuasiQuoter
expQuoter name build =
    QuasiQuoter
        { quoteExp = \raw -> do
            loc <- TH.location
            let (l, c) = TH.loc_start loc
            build (Pos l c) raw
        , quotePat = \_ -> fail ("[" ++ name ++ "|...|] can only be used as an expression")
        , quoteType = \_ -> fail ("[" ++ name ++ "|...|] can only be used as an expression")
        , quoteDec = \_ -> fail ("[" ++ name ++ "|...|] can only be used as an expression")
        }
