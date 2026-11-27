-- | Абстрактный синтаксис языка со стеком фреймов.
module Syntax where


-- | Бинарные операции.
data LaBinOp = LaPlus | LaMinus | LaMult | LaDiv | LaLt | LaLe | LaEq
  deriving stock Eq

instance Show LaBinOp where
  show = \case
    LaPlus -> "+"
    LaMinus -> "-"
    LaMult -> "*"
    LaDiv -> "/"
    LaLt -> "<"
    LaLe -> "<="
    LaEq -> "=="

-- | Имена переменных в AST.
type LaName = String

-- | Деревья выражений мини-языка.
data LaExpr
  = LaUnit
  | LaConst Int
  | LaVar LaName
  | LaBinOp LaBinOp LaExpr LaExpr
  | LaIf LaExpr LaExpr LaExpr
  | LaLam LaName LaExpr
  | LaApp LaExpr LaExpr
  | LaSeq LaExpr LaExpr
  | LaAssign LaName LaExpr
  | LaWhile LaExpr LaExpr
  | LaBreak
  | LaContinue
  | LaGen LaExpr
  | LaYield LaExpr
  | LaNext LaExpr
  | LaSpawn LaExpr
  | LaSuspend
  deriving stock Eq

instance Show LaExpr where
  show = \case
    LaUnit -> "unit"
    LaConst value -> show value
    LaVar name -> name
    LaBinOp op l r -> parens $ show l <> " " <> show op <> " " <> show r
    LaIf c t e -> parens $ "if " <> show c <> " then " <> show t <> " else " <> show e
    LaLam name body -> parens $ "\\" <> name <> " -> " <> show body
    LaApp l r -> parens $ show l <> " " <> show r
    LaSeq l r -> show l <> "\n" <> show r
    LaAssign name e -> name <> " := " <> show e
    LaWhile c b -> "while " <> show c <> " {\n" <> show b <> "\n}"
    LaBreak -> "break"
    LaContinue -> "continue"
    LaGen e -> "gen {\n" <> show e <> "\n}"
    LaYield e -> "yield " <> show e
    LaNext e -> "next " <> show e
    LaSpawn e -> "spawn {\n" <> show e <> "\n}"
    LaSuspend -> "suspend"
    where
      parens s = "(" <> s <> ")"
