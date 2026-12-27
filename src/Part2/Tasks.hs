module Part2.Tasks where

data BinaryOp = Plus | Minus | Times deriving (Show, Eq)

data Term
    = IntConstant {intValue :: Int} -- числовая константа
    | Variable {varName :: String} -- переменная
    | BinaryTerm {op :: BinaryOp, lhv :: Term, rhv :: Term} -- бинарная операция
    deriving (Show, Eq)

-- Для бинарных операций необходима не только реализация, но и адекватные
-- ассоциативность и приоритет
(|+|) :: Term -> Term -> Term
(|+|) = BinaryTerm Plus
(|-|) :: Term -> Term -> Term
(|-|) = BinaryTerm Minus
(|*|) :: Term -> Term -> Term
(|*|) = BinaryTerm Times

infixl 6 |+|, |-|
infixl 7 |*|

-- Заменить переменную `varName` на `replacement`
-- во всём выражении `expression`
replaceVar :: String -> Term -> Term -> Term
replaceVar name replacement expression = case expression of
    Variable v | v == name          -> replacement
    BinaryTerm operation left right -> BinaryTerm
                                           operation
                                           (replaceVar name replacement left)
                                           (replaceVar name replacement right)
    _                               -> expression

-- Посчитать значение выражения `Term`
-- если оно состоит только из констант
evaluate :: Term -> Term
evaluate (BinaryTerm operation left right) =
    case (evaluate left, evaluate right) of
        (IntConstant x, IntConstant y) -> IntConstant (apply operation x y)
        (x,             y)             -> BinaryTerm operation x y
    where
        apply Plus  = (+)
        apply Minus = (-)
        apply Times = (*)
evaluate term = term
