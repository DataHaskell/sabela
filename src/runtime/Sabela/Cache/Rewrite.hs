{-# LANGUAGE OverloadedStrings #-}

{- | Turning a cached cell back into a cell that restores instead of computing.

A cell is read as scripths reads it, unit by unit, and each value it binds —
@x <- act@, @x = e@, @let x = e@ — becomes a 'Binder' with a numbered slot.
On a cache hit the cell is rewritten in place, keeping source order:

* @x <- act@ becomes @x <- restore "path" "Type" $ act@ (the action is only
  the type witness and never runs);
* @x = e@ (with its signature) is renamed to a witness binding the restore
  reads its type from, followed by @x <- restore "path" "Type" (pure witness)@;
* expression statements are dropped, their output replayed from the cache;
* everything else (functions, types, instances, imports, flags) runs as written.

A cell the rewrite cannot preserve the meaning of is refused with a reason
rather than half-cached: a splice, a pattern bind, a name bound twice, a value
binding that refers to itself, or one a declaration earlier in the cell uses
(that declaration would capture the old value).
-}
module Sabela.Cache.Rewrite (
    Binder (..),
    BindForm (..),
    analyseCell,
    hitSource,
    storeStatement,
    typeQuery,
    monomorphicType,
) where

import Data.Char (isAlphaNum, isLower, isSpace)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Sabela.Parse (cellNames)
import ScriptHs.Parser (parseScriptNumbered)
import ScriptHs.Render (Kind (..), Piece (..), bindStatementBody, lineText, numberedPieces)

data BindForm = Monadic | Pure
    deriving (Eq, Show)

data Binder = Binder
    { bName :: Text
    , bSlot :: Text
    , bForm :: BindForm
    }
    deriving (Eq, Show)

-- | The unit-level view of a cell, in source order.
data Unit
    = Verbatim [Text]
    | Expression [Text]
    | MonadicBind Text Text [Text]
    -- ^ binder, text after the arrow on the lead line, continuations
    | PureBind Bool Text [Text]
    -- ^ whether written with @let@, binder, all lines
    | Signature Text [Text]
    | Declaration [Text]
    | Splice
    | PatternBind Text

analyseCell :: Text -> Either Text [Binder]
analyseCell src = do
    let units = cellUnits src
    mapM_ refuse units
    let names = [n | u <- units, Just (n, _) <- [binderOf u]]
        dup = [n | (n, k) <- M.toList (M.fromListWith (+) [(n, 1 :: Int) | n <- names]), k > 1]
    case dup of
        (n : _) -> Left ("`" <> n <> "` is bound more than once")
        [] -> pure ()
    mapM_ checkSelfReference units
    checkEarlierUses units
    pure
        [ Binder n ("v" <> T.pack (show i)) form
        | (i, (n, form)) <- zip [0 :: Int ..] [b | u <- units, Just b <- [binderOf u]]
        ]
  where
    refuse Splice = Left "it runs a Template Haskell splice"
    refuse (PatternBind p) = Left ("it binds a pattern (`" <> p <> "`), not a name")
    refuse _ = Right ()

binderOf :: Unit -> Maybe (Text, BindForm)
binderOf (MonadicBind n _ _) = Just (n, Monadic)
binderOf (PureBind _ n _) = Just (n, Pure)
binderOf _ = Nothing

{- | A pure binding is restored under a renamed witness, so a right-hand side
mentioning its own name would end up referring to the old value instead.
-}
checkSelfReference :: Unit -> Either Text ()
checkSelfReference (PureBind _ n ls)
    | n `elem` drop 1 (identifiers (T.unlines ls)) =
        Left ("`" <> n <> "` refers to itself")
checkSelfReference _ = Right ()

{- | In GHCi a declaration grouped before a value binding can still see it; once
the binding becomes a restore statement after it, it would see the previous
value instead.
-}
checkEarlierUses :: [Unit] -> Either Text ()
checkEarlierUses = go S.empty
  where
    go _ [] = Right ()
    go seen (u : rest) = case binderOf u of
        Just (n, _)
            | n `S.member` seen ->
                Left ("`" <> n <> "` is used by a declaration above it in the cell")
        _ -> go (S.union seen (declUses u)) rest
    declUses (Declaration ls) = snd (cellNames (T.unlines ls))
    declUses (Signature _ ls) = snd (cellNames (T.unlines ls))
    declUses _ = S.empty

cellUnits :: Text -> [Unit]
cellUnits src = map toUnit (numberedPieces numbered)
  where
    (_, numbered) = parseScriptNumbered src
    toUnit (_, piece) = case piece of
        PUnit kind ls -> classify kind (map lineText ls)
        other -> Verbatim [pieceText other]
    pieceText PBlank = ""
    pieceText (PGhciCommand t) = t
    pieceText (PPragma t) = t
    pieceText (PImport t) = t
    pieceText (PUnit _ ls) = T.unlines (map lineText ls)

classify :: Kind -> [Text] -> Unit
classify _ [] = Verbatim []
classify kind ls@(lead : conts) = case kind of
    KComment -> Verbatim ls
    KTHSplice -> Splice
    KIOBind -> case splitBind lead of
        Just (pat, after)
            | Just n <- plainBinder pat -> MonadicBind n after conts
            | otherwise -> PatternBind (T.strip pat)
        Nothing -> Expression ls
    KDeclaration -> declaration lead
    KAction -> case T.stripPrefix "let " (T.stripStart lead) of
        Just rest | Just (n, after) <- leadIdent rest, isEquation after -> PureBind True n ls
        Just _ -> Verbatim ls
        Nothing -> Expression ls
  where
    declaration l = case leadIdent l of
        Just (n, after)
            | isEquation after -> PureBind False n ls
            | "::" `T.isPrefixOf` T.stripStart after -> Signature n ls
        _ -> Declaration ls

-- | @= rhs@ (a value binding), as opposed to @args = rhs@ or @== x@.
isEquation :: Text -> Bool
isEquation after = case T.stripPrefix "=" (T.stripStart after) of
    Just rest -> not ("=" `T.isPrefixOf` rest)
    Nothing -> False

{- | Split a bind statement at its binding arrow: the pattern before it and the
text after it. scripths decides where the arrow is; this finds the same one.
-}
splitBind :: Text -> Maybe (Text, Text)
splitBind lead = do
    body <- bindStatementBody lead
    let candidates =
            [ (pre, T.drop 2 post)
            | (pre, post) <- T.breakOnAll "<-" lead
            , body `T.isPrefixOf` T.strip (T.drop 2 post)
            ]
    case candidates of
        (c : _) -> Just c
        [] -> Nothing

plainBinder :: Text -> Maybe Text
plainBinder pat =
    let p = T.strip pat
        p' = maybe p T.strip (T.stripPrefix "!" p)
     in case leadIdent p' of
            Just (n, rest) | T.null (T.strip rest) -> Just n
            _ -> Nothing

-- | A leading variable identifier (not a keyword) and what follows it.
leadIdent :: Text -> Maybe (Text, Text)
leadIdent t =
    let s = T.stripStart t
        (ident, rest) = T.span isIdentChar s
     in case T.uncons ident of
            Just (c, _)
                | isLower c || c == '_'
                , ident `notElem` keywords ->
                    Just (ident, rest)
            _ -> Nothing

isIdentChar :: Char -> Bool
isIdentChar c = isAlphaNum c || c == '_' || c == '\''

keywords :: [Text]
keywords =
    [ "case", "class", "data", "default", "deriving", "do", "else", "if", "import"
    , "in", "infix", "infixl", "infixr", "instance", "let", "module", "newtype"
    , "of", "then", "type", "where", "_"
    ]

identifiers :: Text -> [Text]
identifiers = filter (not . T.null) . T.split (not . isIdentChar)

witnessName :: Text -> Text
witnessName n = "sabelaWitness_" <> n

{- | The cell as it runs on a hit. Each binder maps to its stored file and the
type it was stored at. With @keepExpressions@ the expression statements run
too, for outputs that must be live (a table the grid can still query).
-}
hitSource :: Text -> M.Map Text (FilePath, Text) -> Bool -> Text
hitSource src stored keepExpressions =
    T.unlines (concatMap render (cellUnits src))
  where
    restoreCall n = case M.lookup n stored of
        Just (path, ty) ->
            "Sabela.Notebook.Cache.restore " <> quote (T.pack path) <> " " <> quote ty
        Nothing -> "Sabela.Notebook.Cache.cacheMiss " <> quote n
    render u = case u of
        Verbatim ls -> ls
        Declaration ls -> ls
        Expression ls
            | keepExpressions -> ls
            | otherwise -> map (const "") ls
        Signature n ls
            | M.member n stored -> renameLead n ls
            | otherwise -> ls
        MonadicBind n after conts ->
            (n <> " <- " <> restoreCall n <> " $" <> after) : conts
        PureBind _ n ls ->
            renameLead n ls
                ++ [n <> " <- " <> restoreCall n <> " (pure " <> witnessName n <> ")"]
        Splice -> []
        PatternBind _ -> []
    renameLead n (l : rest) =
        let (indent, body) = T.span isSpace l
            (kw, afterKw) = case T.stripPrefix "let " body of
                Just r -> ("let ", r)
                Nothing -> ("", body)
         in (indent <> kw <> witnessName n <> T.drop (T.length n) afterKw) : rest
    renameLead _ [] = []

{- | The silent statement that writes a cell's values to @dir@ after it ran.
-}
storeStatement :: FilePath -> [Binder] -> Text
storeStatement dir binders =
    "Sabela.Notebook.Cache.store "
        <> quote (T.pack dir)
        <> " ["
        <> T.intercalate
            ", "
            ["Sabela.Notebook.Cache.slot " <> quote (bSlot b) <> " " <> bName b | b <- binders]
        <> "]"

-- | The query that asks GHCi for each binder's type, one @:type@ per line.
typeQuery :: [Binder] -> Text
typeQuery bs = T.unlines [":type " <> bName b | b <- bs]

{- | A stored value has to have exactly one type. Polymorphic bindings would be
defaulted when stored and come back at the default type, so they are refused:
anything with a context, a @forall@, or a type variable.
-}
monomorphicType :: Text -> Bool
monomorphicType ty =
    not ("=>" `T.isInfixOf` ty)
        && not ("forall" `T.isInfixOf` ty)
        && not (any isTyVar (identifierWords (dropStrings ty)))
  where
    isTyVar w = case T.uncons w of
        Just (c, _) -> (isLower c || c == '_') && not ("." `T.isInfixOf` w)
        Nothing -> False
    identifierWords = filter (not . T.null) . T.split (\c -> not (isIdentChar c || c == '.'))
    dropStrings t = case T.breakOn "\"" t of
        (pre, "") -> pre
        (pre, rest) -> pre <> dropStrings (T.drop 1 (snd (T.breakOn "\"" (T.drop 1 rest))))

quote :: Text -> Text
quote = T.pack . show . T.unpack
