module Main where

-- ============================================================
-- 1. 数据定义（已经写好，不用改）
-- ============================================================

-- 变量环境：用最朴素的关联列表表示，例如 [("x", 2.0), ("y", 5.0)]
type Env = [(String, Double)]

-- 扩展后的表达式 AST
data Expr
  = Val Double          -- 常量
  | Var String          -- 变量，如 x, y
  | Add Expr Expr       -- 加法
  | Sub Expr Expr       -- 减法
  | Mul Expr Expr       -- 乘法
  | Div Expr Expr       -- 除法
  deriving (Eq, Show)

-- 错误类型（用 Either 代替 Maybe，报告更明确的错误原因）
data EvalError
  = UnboundVar String   -- 未定义的变量
  | DivByZero           -- 除以 0
  deriving (Eq, Show)

-- ============================================================
-- 2. 你需要完成的 3 个函数（把 undefined 替换掉）
-- ============================================================

-- 任务 1：带环境的安全求值
-- 提示：
--   * 查找变量可以用 Prelude 自带的 lookup :: Eq a => a -> [(a, b)] -> Maybe b
--   * 如果 lookup 返回 Nothing，转成 Left (UnboundVar name)
--   * 除法时如果分母为 0，返回 Left DivByZero
--   * Either 也是 Monad / Applicative，可以直接用 <$>、<*> 或 do 记法
eval :: Env -> Expr -> Either EvalError Double
eval env expr = case expr of
    Val n -> Right n
    Var name -> case (lookup name env) of
      Just val -> Right val
      Nothing  -> Left (UnboundVar name)
    Add a b -> (+) <$> eval env a <*> eval env b
    Sub a b -> (-) <$> eval env a <*> eval env b
    Mul a b -> (*) <$> eval env a <*> eval env b
    Div a b -> do
        c <- eval env b
        case c of
            0 -> Left DivByZero
            _ -> (/) <$> eval env a <*> (Right c)

-- 任务 2：常量折叠（化简）
-- 要求：把能直接算出来的纯常量子表达式折叠成一个 Val，并做最基础的代数化简：
--   * Add (Val 0) e  -> e,   Add e (Val 0) -> e
--   * Mul (Val 0) _  -> Val 0, Mul _ (Val 0) -> Val 0
--   * Mul (Val 1) e  -> e,   Mul e (Val 1) -> e
--   * Add/Sub/Mul 左右都是 Val 时直接算出结果
--   * 别忘了递归化简子节点！
simplify :: Expr -> Expr
simplify expr = case expr of
    Val n -> Val n
    Var n -> Var n
    Add expr (Val 0) -> simplify expr
    Add (Val 0) expr -> simplify expr
    Add (Val a) (Val b) -> Val (a + b)
    Add a' b' -> Add (simplify a') (simplify b')
    Sub expr (Val 0) -> simplify expr
    Sub (Val a) (Val b) -> Val (a - b)
    Sub a' b' -> Sub (simplify a') (simplify b')
    Mul (Val 1) expr -> simplify expr
    Mul expr (Val 1) -> simplify expr
    Mul (Val a) (Val b) -> Val (a * b)
    Mul _ (Val 0) -> Val 0
    Mul (Val 0) _ -> Val 0
    Mul a' b' -> Mul (simplify a') (simplify b')
    Div expr (Val 1) -> simplify expr
    Div (Val a) (Val b) -> Val (a / b)
    Div a' b' -> Div (simplify a') (simplify b')

-- 任务 3：符号求导（对指定变量 var 求一阶偏导）
-- 提示（高中微积分规则）：
--   * d/dx (c)     = 0
--   * d/dx (x)     = 1,   d/dx (y) = 0
--   * d/dx (a + b) = a' + b'
--   * d/dx (a - b) = a' - b'
--   * d/dx (a * b) = a' * b + a * b'
--   * d/dx (a / b) = (a' * b - a * b') / (b * b)
--   * 建议最后顺手包一层 simplify，不然结果会有一堆 0 和 1
diff :: String -> Expr -> Expr
diff var expr = simplify $ case expr of
    Var v -> if v == var then Val 1 else Val 0
    Add a b -> Add (diff var a) (diff var b)
    Sub a b -> Sub (diff var a) (diff var b)
    Mul a b -> Add (Mul a (diff var b)) (Mul (diff var a) b)
    Div a b -> Div (Sub (Mul (diff var a) b) (Mul a (diff var b))) (Mul b b)
    _ -> Val 0

-- ============================================================
-- 3. 测试 Harness（直接 runghc Challenge.hs 运行）
-- ============================================================

assertEq :: (Eq a, Show a) => String -> a -> a -> IO Bool
assertEq name expected actual
  | expected == actual = do
      putStrLn $ "[PASS] " ++ name
      return True
  | otherwise = do
      putStrLn $ "[FAIL] " ++ name
      putStrLn $ "       期望: " ++ show expected
      putStrLn $ "       实际: " ++ show actual
      return False

main :: IO ()
main = do
  let env = [("x", 3.0), ("y", 4.0)]
  -- x^2 + 2*y
  let e1 = Add (Mul (Var "x") (Var "x")) (Mul (Val 2) (Var "y"))
  -- (x + 1) / (y - 4)  => 除以 0
  let e2 = Div (Add (Var "x") (Val 1)) (Sub (Var "y") (Val 4))
  -- z + 1  => 未定义变量
  let e3 = Add (Var "z") (Val 1)
  -- (0 + x) * 1 + (2 * 3)
  let e4 = Add (Mul (Add (Val 0) (Var "x")) (Val 1)) (Mul (Val 2) (Val 3))
  -- d/dx (x * x + 2 * y) => 化简后在 x=3 处求值应为 2*3 = 6
  let d1 = diff "x" e1
  -- d/dx (x / (x + 1)) 在 x=1 处求值应为 1 / (2^2) = 0.25
  let d2 = diff "x" (Div (Var "x") (Add (Var "x") (Val 1)))

  results <- sequence
    [ assertEq "eval 正常表达式"       (Right 17.0)              (eval env e1)
    , assertEq "eval 除零错误"         (Left DivByZero)          (eval env e2)
    , assertEq "eval 未定义变量"       (Left (UnboundVar "z"))   (eval env e3)
    , assertEq "simplify 常量折叠与0/1" (Add (Var "x") (Val 6))  (simplify e4)
    , assertEq "diff x^2+2y 在 x=3"    (Right 6.0)               (eval env d1)
    , assertEq "diff x/(x+1) 在 x=1"   (Right 0.25)              (eval [("x", 1.0)] d2)
    ]

  let passed = length (filter id results)
      total  = length results
  putStrLn $ "\n结果: " ++ show passed ++ " / " ++ show total ++ " 通过"
