import Data.Char qualified as Char

type Env = [(String, Bool)]

data Expr
  = Val Bool
  | Var String
  | And Expr Expr
  | Nand Expr Expr
  | Or Expr Expr
  | Nor Expr Expr
  | Xor Expr Expr
  | Xnor Expr Expr
  | Not Expr
  deriving (Eq, Show)

data EvalError
  = VariableNotFound String
  deriving (Eq, Show)

data ParseError
  = ParenthesesNotMatch
  | ExtraneousVariable
  | ExpectedVariableForOperator String
  | UnexpectedEof
  deriving (Eq, Show)

data Error
  = ParseErr ParseError
  | EvalErr EvalError
  | EmptyExpr
  deriving (Eq, Show)


upper :: String -> String
upper = map Char.toUpper

eval :: String -> Env -> Either Error Bool
eval expr env = case parse (tokenise expr) of
    Left e -> Left (ParseErr e)
    Right (Just expr) -> case evalExpr expr env of
      Left e -> Left (EvalErr e)
      Right b -> Right b
    _ -> Left EmptyExpr


evalExpr :: Expr -> Env -> Either EvalError Bool
evalExpr expr env = case expr of
  Val a -> Right a
  Var v -> case (lookup v env) of
    Just val -> Right val
    Nothing -> Left (VariableNotFound v)
  And expr1 expr2 -> (&&) <$> (evalExpr expr1 env) <*> (evalExpr expr2 env)
  Nand expr1 expr2 -> ((\a b -> not (a && b)) <$> (evalExpr expr1 env) <*> (evalExpr expr2 env))
  Or expr1 expr2 -> (||) <$> (evalExpr expr1 env) <*> (evalExpr expr2 env)
  Nor expr1 expr2 -> ((\a b -> not (a || b)) <$> (evalExpr expr1 env) <*> (evalExpr expr2 env))
  Xor expr1 expr2 -> (/=) <$> (evalExpr expr1 env) <*> (evalExpr expr2 env)
  Xnor expr1 expr2 -> (==) <$> (evalExpr expr1 env) <*> (evalExpr expr2 env)
  Not expr -> (not) <$> (evalExpr expr env)

tokenise :: String -> [String]
tokenise = words . concatMap pad
  where
    pad '(' = " ( "
    pad ')' = " ) "
    pad c   = [c]

parse :: [String] -> Either ParseError (Maybe Expr)
parse [] = Right Nothing
parse ts = do
  (expr, rest) <- parseOr ts
  case rest of
    [] -> Right (Just expr)
    _ -> Left ExtraneousVariable

type ParseOp = [String] -> Either ParseError (Expr, [String])

parseOr :: ParseOp
parseOr ts = do
  (expr, rest) <- parseXor ts
  go expr rest
    where
      go acc [] = Right (acc, [])
      go acc (t : rest) = case upper t of
        "OR" -> do
          (expr', rest') <- parseXor rest
          go (Or acc expr') rest'
        "NOR" -> do
          (expr', rest') <- parseXor rest
          go (Nor acc expr') rest'
        _ -> Right (acc, t : rest)

parseXor :: ParseOp
parseXor ts = do
  (expr, rest) <- parseAnd ts
  go expr rest
    where
      go acc [] = Right (acc, [])
      go acc (t : rest) = case upper t of
        "XOR" -> do
          (expr', rest') <- parseAnd rest
          go (Xor acc expr') rest'
        "XNOR" -> do
          (expr', rest') <- parseAnd rest
          go (Xnor acc expr') rest'
        _ -> Right (acc, t : rest)


parseAnd :: ParseOp
parseAnd ts = parseNot ts >>= uncurry go
    where
      go acc [] = Right (acc, [])
      go acc (t : rest) = case upper t of
        "AND" -> do
          (expr', rest') <- parseNot rest
          go (And acc expr') rest'
        "NAND" -> do
          (expr', rest') <- parseNot rest
          go (Nand acc expr') rest'
        _ -> Right (acc, t : rest)


parseNot :: ParseOp
parseNot [] = Left (ExpectedVariableForOperator "NOT")
parseNot (t : rest) =
  case upper t of
    "NOT" -> do
      (expr, rest') <- parseNot rest
      Right (Not expr, rest')
    _ -> parseAtom (t : rest)   -- 原样拼回去传给 parseAtom


isOperatorOrParen :: String -> Bool
isOperatorOrParen t = case upper t of
  "AND"  -> True
  "NAND" -> True
  "OR"   -> True
  "NOR"  -> True
  "XOR"  -> True
  "XNOR" -> True
  "NOT"  -> True
  "("    -> True
  ")"    -> True
  _      -> False

parseAtom :: ParseOp
parseAtom [] = Left UnexpectedEof
parseAtom ("(" : rest) = do
  (expr, rest') <- parseOr rest
  case rest' of
    (")" : rest'') -> Right (expr, rest'')
    _              -> Left ParenthesesNotMatch
parseAtom (t : rest) = if (isOperatorOrParen t) then (Left (ExpectedVariableForOperator t)) else Right ((Var t), rest)
