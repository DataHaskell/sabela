{-# LANGUAGE TemplateHaskellQuotes #-}

{- | Lightweight Haskell expression parser for @#{expr}@ quasiquote splices,
using only GHC boot libraries (@base@ + @template-haskell@). Infix chains emit
'TH.UInfixE' so GHC's renamer resolves actual operator fixities.
-}
module Sabela.Notebook.Quote.HsExpr (
    parseHsExpr,
) where

import Data.Char (isAlphaNum, isDigit, isLower, isSpace, isUpper)
import Data.List (isPrefixOf)
import qualified Language.Haskell.TH as TH

data Tok
    = TIdent !String
    | TCon !String
    | TOp !String
    | TInt !Integer
    | TFloat !Rational
    | TStr !String
    | TChar !Char
    | TLParen
    | TRParen
    | TLBrack
    | TRBrack
    | TComma
    | TBackslash
    | TArrow
    | TColonColon
    | TEquals
    | TSemi
    | TBacktick
    deriving (Eq, Show)

parseHsExpr :: String -> Either String TH.Exp
parseHsExpr raw = do
    toks <- lexHs raw
    case toks of
        [] -> Left "empty #{...} interpolation"
        _ -> do
            (e, rest) <- pExpr toks
            case rest of
                [] -> Right e
                (t : _) -> Left ("unexpected token in #{...}: " ++ show t)

lexHs :: String -> Either String [Tok]
lexHs [] = Right []
lexHs (c : cs)
    | isSpace c = lexHs cs
lexHs ('-' : '-' : cs) = lexHs (dropWhile (/= '\n') cs)
lexHs ('(' : cs) = (TLParen :) <$> lexHs cs
lexHs (')' : cs) = (TRParen :) <$> lexHs cs
lexHs ('[' : cs) = (TLBrack :) <$> lexHs cs
lexHs (']' : cs) = (TRBrack :) <$> lexHs cs
lexHs (',' : cs) = (TComma :) <$> lexHs cs
lexHs (';' : cs) = (TSemi :) <$> lexHs cs
lexHs ('`' : cs) = (TBacktick :) <$> lexHs cs
lexHs ('\\' : cs) = (TBackslash :) <$> lexHs cs
lexHs ('"' : cs) = case reads ('"' : cs) of
    [(s, rest)] -> (TStr s :) <$> lexHs rest
    _ -> Left "invalid string literal in #{...}"
lexHs ('\'' : cs) = case reads ('\'' : cs) of
    [(ch, rest)] -> (TChar ch :) <$> lexHs rest
    _ -> Left "invalid char literal in #{...}"
lexHs s@(c : _)
    | isDigit c = lexNum s
    | isLower c || c == '_' =
        let (w, rest) = span isIdentChar s
         in (TIdent w :) <$> lexHs rest
    | isUpper c = lexQualOrCon s
    | isOpChar c =
        let (op, rest) = span isOpChar s
            tok = case op of
                "->" -> TArrow
                "::" -> TColonColon
                "=" -> TEquals
                _ -> TOp op
         in (tok :) <$> lexHs rest
    | otherwise = Left ("unexpected character in #{...}: " ++ show c)

lexNum :: String -> Either String [Tok]
lexNum s =
    let (intPart, r1) = span isDigit s
     in case r1 of
            ('.' : d : r2)
                | isDigit d ->
                    let (fracPart, r3) = span isDigit (d : r2)
                        numStr = intPart ++ "." ++ fracPart
                     in (TFloat (toRational (read numStr :: Double)) :) <$> lexHs r3
            _ -> (TInt (read intPart) :) <$> lexHs r1

lexQualOrCon :: String -> Either String [Tok]
lexQualOrCon s =
    let (con, rest) = span isIdentChar s
     in case rest of
            ('.' : r1@(c : _))
                | isLower c || c == '_' ->
                    let (w, r2) = span isIdentChar r1
                     in (TIdent (con ++ "." ++ w) :) <$> lexHs r2
                | isUpper c -> do
                    toks <- lexQualOrCon r1
                    case toks of
                        (TIdent q : ts) -> Right (TIdent (con ++ "." ++ q) : ts)
                        (TCon q : ts) -> Right (TCon (con ++ "." ++ q) : ts)
                        (TOp q : ts) -> Right (TOp (con ++ "." ++ q) : ts)
                        _ -> Right (TCon con : toks)
                | isOpChar c ->
                    let (op, r2) = span isOpChar r1
                     in (TOp (con ++ "." ++ op) :) <$> lexHs r2
            _ -> (TCon con :) <$> lexHs rest

isIdentChar :: Char -> Bool
isIdentChar c = isAlphaNum c || c == '_' || c == '\''

isOpChar :: Char -> Bool
isOpChar c = c `elem` ("!#$%&*+./<=>?@\\^|-~:" :: String)

pExpr :: [Tok] -> Either String (TH.Exp, [Tok])
pExpr (TIdent "if" : ts) = do
    (c, r1) <- pExpr ts
    r2 <- expectIdent "then" r1
    (t, r3) <- pExpr r2
    r4 <- expectIdent "else" r3
    (f, r5) <- pExpr r4
    Right (TH.CondE c t f, r5)
pExpr (TBackslash : ts) = do
    (pats, r1) <- pLamPats ts
    (body, r2) <- pExpr r1
    Right (TH.LamE pats body, r2)
pExpr (TIdent "let" : ts) = do
    (decls, r1) <- pLetDecls ts
    (body, r2) <- pExpr r1
    Right (TH.LetE decls body, r2)
pExpr ts = do
    (e, r1) <- pInfix ts
    case r1 of
        (TColonColon : r2) -> do
            (ty, r3) <- pType r2
            Right (TH.SigE e ty, r3)
        _ -> Right (e, r1)

pLamPats :: [Tok] -> Either String ([TH.Pat], [Tok])
pLamPats (TArrow : ts) = Right ([], ts)
pLamPats (TIdent "_" : ts) = (\(ps, r) -> (TH.WildP : ps, r)) <$> pLamPats ts
pLamPats (TIdent v : ts) = (\(ps, r) -> (TH.VarP (TH.mkName v) : ps, r)) <$> pLamPats ts
pLamPats (TLParen : ts) = do
    (p, r1) <- pPat ts
    case r1 of
        (TComma : r2) -> do
            (ps, r3) <- pCommaPats r2
            (\(rest, r4) -> (TH.TupP (p : ps) : rest, r4)) <$> pLamPats r3
        (TRParen : r2) -> (\(rest, r3) -> (p : rest, r3)) <$> pLamPats r2
        _ -> Left "expected ')' in lambda pattern"
pLamPats _ = Left "expected '->' in lambda inside #{...}"

pPat :: [Tok] -> Either String (TH.Pat, [Tok])
pPat (TIdent "_" : ts) = Right (TH.WildP, ts)
pPat (TIdent v : ts) = Right (TH.VarP (TH.mkName v), ts)
pPat _ = Left "unsupported pattern in lambda inside #{...}"

pCommaPats :: [Tok] -> Either String ([TH.Pat], [Tok])
pCommaPats ts = do
    (p, r1) <- pPat ts
    case r1 of
        (TComma : r2) -> (\(ps, r) -> (p : ps, r)) <$> pCommaPats r2
        (TRParen : r2) -> Right ([p], r2)
        _ -> Left "expected ')' in tuple pattern"

pLetDecls :: [Tok] -> Either String ([TH.Dec], [Tok])
pLetDecls (TIdent v : TEquals : ts) = do
    (rhs, r1) <- pExpr ts
    let d = TH.ValD (TH.VarP (TH.mkName v)) (TH.NormalB rhs) []
    case r1 of
        (TSemi : r2) -> (\(ds, r) -> (d : ds, r)) <$> pLetDecls r2
        (TIdent "in" : r2) -> Right ([d], r2)
        _ -> Left "expected 'in' after let binding in #{...}"
pLetDecls _ = Left "expected binding in let inside #{...}"

pInfix :: [Tok] -> Either String (TH.Exp, [Tok])
pInfix ts = do
    (lhs, r1) <- pApp ts
    go lhs r1
  where
    go e (TOp op : rest) = do
        (rhs, r2) <- pApp rest
        go (TH.UInfixE e (opExp op) rhs) r2
    go e (TBacktick : TIdent fn : TBacktick : rest) = do
        (rhs, r2) <- pApp rest
        go (TH.UInfixE e (TH.VarE (TH.mkName fn)) rhs) r2
    go e rest = Right (e, rest)

opExp :: String -> TH.Exp
opExp op
    | ":" `isPrefixOf` op = TH.ConE (TH.mkName op)
    | otherwise = TH.VarE (TH.mkName op)

pApp :: [Tok] -> Either String (TH.Exp, [Tok])
pApp (TOp "-" : ts) = do
    (e, r) <- pApp ts
    Right (TH.AppE (TH.VarE 'negate) e, r)
pApp ts = do
    (f, r1) <- pAtom ts
    go f r1
  where
    go acc rest = case pAtomMaybe rest of
        Nothing -> Right (acc, rest)
        Just res -> do
            (arg, r2) <- res
            go (TH.AppE acc arg) r2

pAtomMaybe :: [Tok] -> Maybe (Either String (TH.Exp, [Tok]))
pAtomMaybe [] = Nothing
pAtomMaybe (t : _)
    | t
        `elem` [TRParen, TRBrack, TComma, TArrow, TColonColon, TEquals, TSemi, TBacktick] =
        Nothing
pAtomMaybe (TOp _ : _) = Nothing
pAtomMaybe (TIdent kw : _)
    | kw `elem` ["then", "else", "in"] = Nothing
pAtomMaybe ts = Just (pAtom ts)

pAtom :: [Tok] -> Either String (TH.Exp, [Tok])
pAtom (TIdent v : ts)
    | v `notElem` ["if", "then", "else", "let", "in"] =
        Right (TH.VarE (TH.mkName v), ts)
pAtom (TCon c : ts) = Right (TH.ConE (TH.mkName c), ts)
pAtom (TInt n : ts) = Right (TH.LitE (TH.IntegerL n), ts)
pAtom (TFloat r : ts) = Right (TH.LitE (TH.RationalL r), ts)
pAtom (TStr s : ts) = Right (TH.LitE (TH.StringL s), ts)
pAtom (TChar c : ts) = Right (TH.LitE (TH.CharL c), ts)
pAtom (TLParen : TRParen : ts) = Right (TH.TupE [], ts)
pAtom (TLParen : TOp op : TRParen : ts) = Right (opExp op, ts)
pAtom (TLParen : ts) = do
    (e, r1) <- pExpr ts
    case r1 of
        (TRParen : r2) -> Right (TH.ParensE e, r2)
        (TComma : r2) -> do
            (es, r3) <- pCommaExprs TRParen r2
            Right (TH.TupE (map Just (e : es)), r3)
        _ -> Left "expected ')' in #{...}"
pAtom (TLBrack : TRBrack : ts) = Right (TH.ListE [], ts)
pAtom (TLBrack : ts) = do
    (es, r1) <- pCommaExprs TRBrack ts
    Right (TH.ListE es, r1)
pAtom (t : _) = Left ("unexpected token in #{...}: " ++ show t)
pAtom [] = Left "unexpected end of #{...} interpolation"

pCommaExprs :: Tok -> [Tok] -> Either String ([TH.Exp], [Tok])
pCommaExprs close ts = do
    (e, r1) <- pExpr ts
    case r1 of
        (TComma : r2) -> (\(es, r) -> (e : es, r)) <$> pCommaExprs close r2
        (t : r2) | t == close -> Right ([e], r2)
        _ -> Left ("expected closing delimiter " ++ show close ++ " in #{...}")

pType :: [Tok] -> Either String (TH.Type, [Tok])
pType (TCon c : ts) = Right (TH.ConT (TH.mkName c), ts)
pType (TLBrack : ts) = do
    (t, r1) <- pType ts
    case r1 of
        (TRBrack : r2) -> Right (TH.AppT TH.ListT t, r2)
        _ -> Left "expected ']' in list type inside #{...}"
pType _ = Left "unsupported type annotation inside #{...}"

expectIdent :: String -> [Tok] -> Either String [Tok]
expectIdent want (TIdent got : ts) | want == got = Right ts
expectIdent want _ = Left ("expected '" ++ want ++ "' in #{...}")
