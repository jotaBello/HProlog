{-|
Module      : Parser
Description : Lexer and recursive-descent parser for pure Prolog
License     : MIT

Parses Prolog programs, single clauses, goals, standalone terms, and
unification equation lists, including list sugar, single-quoted atoms,
line comments, and anonymous wildcard freshening.
-}
module Parser
  ( parseProgram
  , parseClauseStr
  , parseGoalStr
  , parseTermStr
  , parseEquationsStr
  ) where

import Data.Char (isAlphaNum, isDigit, isLower, isSpace, isUpper)
import Data.List (nub)
import Syntax
  ( Term(..)
  , Clause(..)
  , Var
  , Program
  , Goal
  , atom
  , nil
  , fromList
  , fromListWithTail
  , varsInTerm
  , varsInGoal
  , varsInClause
  )

-- ============================================================================
-- 1. Lexer (Tokenizer)
-- ============================================================================

data Token
  = TAtom String
  | TFunctor String   -- Atom immediately followed by '(' (no whitespace)
  | TNum String
  | TVar String
  | TLParen
  | TRParen
  | TLBracket
  | TRBracket
  | TComma
  | TBar
  | TDot
  | TNeck       -- :-
  | TEq         -- =
  deriving (Eq, Show)

tokenize :: String -> Either String [Token]
tokenize [] = Right []
tokenize (c : cs)
  | isSpace c = tokenize cs
  | c == '%'  = tokenize (dropWhile (/= '\n') cs)
tokenize (':' : '-' : cs) = (TNeck :)     <$> tokenize cs
tokenize ('(' : cs)       = (TLParen :)   <$> tokenize cs
tokenize (')' : cs)       = (TRParen :)   <$> tokenize cs
tokenize ('[' : cs)       = (TLBracket :) <$> tokenize cs
tokenize (']' : cs)       = (TRBracket :) <$> tokenize cs
tokenize (',' : cs)       = (TComma :)    <$> tokenize cs
tokenize ('|' : cs)       = (TBar :)      <$> tokenize cs
tokenize ('.' : cs)       = (TDot :)      <$> tokenize cs
tokenize ('=' : cs)       = (TEq :)       <$> tokenize cs
tokenize ('\'' : cs) = do
  (quoted, rest) <- readQuoted cs
  emitAtom quoted rest
tokenize input@(c : _)
  | isDigit c =
      let (num, rest) = span isDigit input
      in (TNum num :) <$> tokenize rest
  | isLower c =
      let (ident, rest) = span isIdentChar input
      in emitAtom ident rest
  | isUpper c || c == '_' =
      let (ident, rest) = span isIdentChar input
      in (TVar ident :) <$> tokenize rest
  | otherwise =
      Left ("Lexical error: unexpected character '" ++ [c] ++ "'.")

-- Emits TFunctor when '(' immediately follows an atom (ISO Prolog forbids space before '(').
emitAtom :: String -> String -> Either String [Token]
emitAtom name ('(' : rest) = (TFunctor name :) <$> tokenize rest
emitAtom name rest         = (TAtom name :)    <$> tokenize rest

-- Reads a single-quoted atom body, supporting doubled quotes ('') as escapes.
readQuoted :: String -> Either String (String, String)
readQuoted ('\'' : '\'' : cs) = do
  (restQuoted, rest) <- readQuoted cs
  Right ('\'' : restQuoted, rest)
readQuoted ('\'' : cs) = Right ("", cs)
readQuoted (c : cs) = do
  (restQuoted, rest) <- readQuoted cs
  Right (c : restQuoted, rest)
readQuoted [] = Left "Lexical error: unclosed single quote."

isIdentChar :: Char -> Bool
isIdentChar c = isAlphaNum c || c == '_'

showToken :: Token -> String
showToken (TAtom s)    = "'" ++ s ++ "'"
showToken (TFunctor s) = "'" ++ s ++ "('"
showToken (TNum n)  = n
showToken (TVar v)  = v
showToken TLParen   = "'('"
showToken TRParen   = "')'"
showToken TLBracket = "'['"
showToken TRBracket = "']'"
showToken TComma    = "','"
showToken TBar      = "'|'"
showToken TDot      = "'.'"
showToken TNeck     = "':-'"
showToken TEq       = "'='"

-- ============================================================================
-- 2. Recursive Descent Parser
-- ============================================================================

parseTerm :: [Token] -> Either String (Term, [Token])
parseTerm (TVar v : rest) = Right (Var v, rest)
parseTerm (TNum n : rest) = Right (atom n, rest)
parseTerm (TFunctor name : rest) = do
  (args, rest1) <- parseTermList rest
  case rest1 of
    TRParen : rest2 -> Right (Struct name args, rest2)
    _               -> Left ("Expected ')' after arguments of '" ++ name ++ "'.")
parseTerm (TAtom name : rest) = Right (atom name, rest)
parseTerm (TLBracket : TRBracket : rest) = Right (nil, rest)
parseTerm (TLBracket : rest) = parseListElems rest
parseTerm [] = Left "Unexpected end of input; expected a term."
parseTerm (tok : _) = Left ("Unexpected token " ++ showToken tok ++ " where a term was expected.")

parseListElems :: [Token] -> Either String (Term, [Token])
parseListElems toks = do
  (elems, mTail, rest) <- go toks
  let term = case mTail of
               Nothing       -> fromList elems
               Just tailTerm -> fromListWithTail elems tailTerm
  Right (term, rest)
  where
    go :: [Token] -> Either String ([Term], Maybe Term, [Token])
    go ts = do
      (x, r) <- parseTerm ts
      case r of
        TComma : r' -> do
          (xs, mTail, r'') <- go r'
          Right (x : xs, mTail, r'')
        TBar : r' -> do
          (tailTerm, r'') <- parseTerm r'
          case r'' of
            TRBracket : r''' -> Right ([x], Just tailTerm, r''')
            _                -> Left "Expected ']' after list tail."
        TRBracket : r' -> Right ([x], Nothing, r')
        _              -> Left "Expected ',', '|' or ']' inside list."

parseTermList :: [Token] -> Either String ([Term], [Token])
parseTermList toks = do
  (t, rest) <- parseTerm toks
  case rest of
    TComma : rest' -> do
      (ts, rest'') <- parseTermList rest'
      Right (t : ts, rest'')
    _ -> Right ([t], rest)

parseGoalList :: [Token] -> Either String ([Term], [Token])
parseGoalList (TNum n : _) =
  Left ("Goal cannot be a number: " ++ n ++ ".")
parseGoalList toks = do
  (t, rest) <- parseTerm toks
  case rest of
    TComma : rest' -> do
      (ts, rest'') <- parseGoalList rest'
      Right (t : ts, rest'')
    _ -> Right ([t], rest)

parseClause :: [Token] -> Either String (Clause, [Token])
parseClause = parseClauseWith True

parseClauseWith :: Bool -> [Token] -> Either String (Clause, [Token])
parseClauseWith _ (TNum n : _) =
  Left ("Clause head cannot be a number: " ++ n ++ ".")
parseClauseWith requireDot toks = do
  (headTerm, rest1) <- parseTerm toks
  case headTerm of
    Var _ -> Left "Clause head cannot be a variable."
    _     ->
      case rest1 of
        TDot : rest2 ->
          Right (freshenClause (Clause headTerm []), rest2)
        [] | not requireDot ->
          Right (freshenClause (Clause headTerm []), [])
        TNeck : rest2 -> do
          (body, rest3) <- parseGoalList rest2
          case rest3 of
            TDot : rest4 -> Right (freshenClause (Clause headTerm body), rest4)
            [] | not requireDot ->
              Right (freshenClause (Clause headTerm body), [])
            TLParen : _ -> Left "No space allowed between a functor and '('."
            _ -> Left "Expected '.' at the end of the rule."
        TLParen : _ -> Left "No space allowed between a functor and '('."
        _ -> Left "Expected '.' or ':-' after clause head."

-- ============================================================================
-- 3. Anonymous Variable Freshening ('_' -> '_1' in clauses, '_#1' in queries)
-- ============================================================================

-- Picks the next '<prefix>k' name not already present in 'used'.
freshAnon :: String -> [Var] -> Int -> (Int, Var)
freshAnon prefix used n =
  let candidate = prefix ++ show n
  in if candidate `elem` used
       then freshAnon prefix used (n + 1)
       else (n + 1, candidate)

freshenTerm :: String -> [Var] -> Int -> Term -> (Int, Term)
freshenTerm prefix used n (Var "_") =
  let (n', v) = freshAnon prefix used n
  in (n', Var v)
freshenTerm _ _ n (Var v) = (n, Var v)
freshenTerm prefix used n (Struct name args) =
  let (n', args') = freshenTerms prefix used n args
  in (n', Struct name args')

freshenTerms :: String -> [Var] -> Int -> [Term] -> (Int, [Term])
freshenTerms _ _ n [] = (n, [])
freshenTerms prefix used n (t : ts) =
  let (n1, t')  = freshenTerm prefix used n t
      (n2, ts') = freshenTerms prefix used n1 ts
  in (n2, t' : ts')

freshenClause :: Clause -> Clause
freshenClause c@(Clause h body) =
  let used        = varsInClause c
      (n1, h')    = freshenTerm "_" used 1 h
      (_,  body') = freshenTerms "_" used n1 body
  in Clause h' body'

freshenGoal :: Goal -> Goal
freshenGoal goal =
  let used = varsInGoal goal
  in snd (freshenTerms "_#" used 1 goal)

freshenEquations :: [(Term, Term)] -> [(Term, Term)]
freshenEquations eqs = snd (go 1 eqs)
  where
    used :: [Var]
    used = nub (concatMap (\(t1, t2) -> varsInTerm t1 ++ varsInTerm t2) eqs)

    go :: Int -> [(Term, Term)] -> (Int, [(Term, Term)])
    go n [] = (n, [])
    go n ((t1, t2) : rest) =
      let (n1, t1')   = freshenTerm "_#" used n t1
          (n2, t2')   = freshenTerm "_#" used n1 t2
          (n3, rest') = go n2 rest
      in (n3, (t1', t2') : rest')

-- ============================================================================
-- 4. Public Entry Points
-- ============================================================================

-- | Parse a complete Prolog program consisting of zero or more dot-terminated clauses.
parseProgram :: String -> Either String Program
parseProgram input = do
  toks <- tokenize input
  go toks
  where
    go :: [Token] -> Either String Program
    go [] = Right []
    go ts = do
      (c, rest) <- parseClause ts
      cs <- go rest
      Right (c : cs)

-- | Parse a single fact or rule (trailing @.@ is optional).
parseClauseStr :: String -> Either String Clause
parseClauseStr input = do
  toks <- tokenize input
  (c, rest) <- parseClauseWith False toks
  case rest of
    [] -> Right c
    _  -> Left "Trailing text after clause."

-- | Parse a conjunction of goal literals (trailing @.@ is optional) and
-- freshen anonymous @_@ variables as @_#1@, @_#2@, etc.
parseGoalStr :: String -> Either String Goal
parseGoalStr input = do
  toks <- tokenize input
  (terms, rest) <- parseGoalList toks
  case rest of
    []          -> Right (freshenGoal terms)
    [TDot]      -> Right (freshenGoal terms)
    TLParen : _ -> Left "No space allowed between a functor and '('."
    _           -> Left "Trailing text at the end of the query."

-- | Parse a single Prolog term (trailing @.@ is optional).
parseTermStr :: String -> Either String Term
parseTermStr input = do
  toks <- tokenize input
  (term, rest) <- parseTerm toks
  case rest of
    []     -> Right term
    [TDot] -> Right term
    _      -> Left "Expected a single term."

-- | Parse a comma-separated list of term equations @t1 = u1, ...@ (trailing @.@
-- is optional) and freshen anonymous @_@ variables as @_#1@, @_#2@, etc.
parseEquationsStr :: String -> Either String [(Term, Term)]
parseEquationsStr input = do
  toks <- tokenize input
  (eqs, rest) <- parseEqList toks
  case rest of
    []     -> Right (freshenEquations eqs)
    [TDot] -> Right (freshenEquations eqs)
    _      -> Left "Trailing text at the end of equations."
  where
    parseEq :: [Token] -> Either String ((Term, Term), [Token])
    parseEq ts = do
      (t1, r1) <- parseTerm ts
      case r1 of
        TEq : r2 -> do
          (t2, r3) <- parseTerm r2
          Right ((t1, t2), r3)
        _ -> Left "Expected '=' between two terms."

    parseEqList :: [Token] -> Either String ([(Term, Term)], [Token])
    parseEqList ts = do
      (eq, r1) <- parseEq ts
      case r1 of
        TComma : r2 -> do
          (eqs', r3) <- parseEqList r2
          Right (eq : eqs', r3)
        _ -> Right ([eq], r1)
