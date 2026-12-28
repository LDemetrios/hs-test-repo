module Part7.Parser where

import Control.Applicative
import Control.Monad

{-
Парсер представляет из себя функцию из входной строки в один из двух вариантов
1. Остаток строки после разбора и сам результат разбора
2. Строковую ошибку
-}
newtype Parser a = Parser {runParser :: String -> Either String (String, a)}

instance Functor Parser where
    fmap f (Parser p) = Parser $ \s -> do
        (rest, a) <- p s
        pure (rest, f a)

instance Applicative Parser where
    pure = Parser . (Right .) . flip (,)

    (<*>) = ap


instance Alternative Parser where
    Parser p <|> Parser q = Parser $ \s -> case (p s, q s) of
                                         (Left m,  Left "") -> Left m
                                         (Left _,  result)  -> result
                                         (success, _)       -> success

    empty = fail ""

instance Monad Parser where
    Parser p >>= f = Parser $ p >=> uncurry (flip $ runParser . f)

instance MonadFail Parser where
    fail = Parser . const . Left

-- | Проверяет что входная строка закончилась, иначе - ошибка
eofP :: Parser ()
eofP = Parser $ \s -> if null s then Right (s, ()) else Left "Expected EOF"

-- | Пытается прочитать заданный символ, если не получилось - ошибка
charP :: Char -> Parser ()
charP c = do
    actual <- anyCharP
    if actual == c then pure () else fail ("Expected " ++ show c)

-- | Пытается прочитать любой символ, если не получилось - ошибка
anyCharP :: Parser Char
anyCharP = Parser $ \s -> case s of
    []       -> Left "Unexpected EOF"
    c : rest -> Right (rest, c)

-- | Пытается прочитать заданную строку, если не получилось - ошибка
stringP :: String -> Parser ()
stringP = mapM_ charP

-- | Парсит 0 и больше раз `p` разделенный `sepP`.
sepBy :: Parser a -> Parser b -> Parser [a]
sepBy p separator = sepBy1 p separator <|> pure []

-- | Парсит 1 и больше раз `p` разделенный `sepP`.
sepBy1 :: Parser a -> Parser b -> Parser [a]
sepBy1 = (.) <$> ((<*>) . ((:) <$>)) <*> ((many .) . ((*>) <*>) . (<$ (,)))
-- Мне так и не удалось выразить many в ~~pointless~~ point-free нотации. Разве что так:
-- where
--     (!) = (<*>) <$> ((:) <$>) <*> (((<|>) $ pure []) . (!)),
-- но тогда те же четыре буквы, но теперь pure.
-- Also, нормальная версия:
-- sepBy1 p separator = (:) <$> p <*> many (separator *> p)

-- | Парсит p, если не получилось возвращает дефолтное значение
optional :: a -> Parser a -> Parser a
optional def p = p <|> pure def
