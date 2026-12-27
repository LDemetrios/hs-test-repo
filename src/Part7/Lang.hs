module Part7.Lang where

import Control.Applicative (Alternative (..))
import Control.Monad (replicateM)
import Data.Char (chr, isDigit, isHexDigit, isSpace)
import Numeric (readHex)
import Part7.Parser
import System.FilePath (isSearchPathSeparator)
import Text.Read (readMaybe)

data Lang
    = List [Lang]
    | Vector [Lang]
    | Map [(Lang, Lang)]
    | Set [Lang]
    | Symbol String
    | Keyword String
    | StringLiteral String
    | IntegerLiteral Integer
    | FloatLiteral Double
    | BooleanLiteral Bool
    | NilLiteral
    | CharacterLiteral Char
    | Quote Lang
    | SyntaxQuote Lang
    | Unquote Lang
    | UnquoteSplicing Lang
    | Deref Lang
    | Metadata Lang Lang
    | AnonymousFunction [Lang]
    | VarQuote Lang
    deriving (Show, Eq)

program = List . (Symbol "do" :)

parse :: String -> Either String Lang
parse source = snd <$> runParser (ignored *> (program <$> many form) <* eofP) source

satisfying :: (Char -> Bool) -> Parser Char
satisfying predicate = do
    c <- anyCharP
    if predicate c then pure c else fail ("Unexpected character " ++ show c)

ignored :: Parser ()
ignored = () <$ many (white <|> comment <|> discard)
    where
        white = () <$ charP ',' <|> (() <$ satisfying isSpace)
        comment = () <$ (charP ';' *> many (satisfying (/= '\n')))
        discard = () <$ (stringP "#_" *> ignored *> form)

form :: Parser Lang
form =
    ( composite '(' ')' List
        <|> composite '[' ']' Vector
        <|> mapForm
        <|> (charP '#' *> composite '{' '}' Set)
        <|> (charP '#' *> composite '(' ')' AnonymousFunction)
        <|> (VarQuote <$> (stringP "#'" *> ignored *> form))
        <|> (UnquoteSplicing <$> (stringP "~@" *> ignored *> form))
        <|> prefixed '\'' Quote
        <|> prefixed '`' SyntaxQuote
        <|> prefixed '~' Unquote
        <|> prefixed '@' Deref
        <|> (Metadata <$> (charP '^' *> ignored *> form) <*> form)
        <|> stringLiteral
        <|> characterLiteral
        <|> atom
    )
        <* ignored

prefixed :: Char -> (Lang -> a) -> Parser a
prefixed c constructor = constructor <$> (charP c *> ignored *> form)

composite :: Char -> Char -> ([Lang] -> Lang) -> Parser Lang
composite open close constructor = constructor <$> (charP open *> ignored *> many form <* charP close)

mapForm :: Parser Lang
mapForm = do
    forms <- charP '{' *> ignored *> many form <* charP '}'
    Map <$> pairs forms
    where
        pairs []             = pure []
        pairs (k : v : rest) = ((k, v) :) <$> pairs rest
        pairs _              = fail "Map requires an even number of forms"

stringLiteral :: Parser Lang
stringLiteral = StringLiteral <$> (charP '"' *> many character <* charP '"')
    where
        character = (charP '\\' *> escape) <|> satisfying (\c -> c /= '"' && c /= '\\')
        escape = do
            c <- anyCharP
            if c == 'u'
                then unicodeChar
                else case lookup c [('n', '\n'), ('r', '\r'), ('t', '\t'), ('b', '\b'), ('f', '\f'), ('"', '"'), ('\\', '\\')] of
                    Just result -> pure result
                    Nothing     -> fail "Unknown string escape"

unicodeChar :: Parser Char
unicodeChar = do
    digits <- replicateM 4 (satisfying isHexDigit)
    case readHex digits of
        [(value, "")] -> pure (chr value)
        _             -> fail "Invalid Unicode escape"

characterLiteral :: Parser Lang
characterLiteral = do
    charP '\\'
    first <- anyCharP
    rest <- many (satisfying tokenChar)
    case first : rest of
        [c]         -> pure (CharacterLiteral c)
        "newline"   -> pure (CharacterLiteral '\n')
        "space"     -> pure (CharacterLiteral ' ')
        "tab"       -> pure (CharacterLiteral '\t')
        "return"    -> pure (CharacterLiteral '\r')
        "backspace" -> pure (CharacterLiteral '\b')
        "formfeed"  -> pure (CharacterLiteral '\f')
        'u' : digits | length digits == 4 && all isHexDigit digits ->
            case readHex digits of
                [(value, "")] -> pure (CharacterLiteral (chr value))
                _             -> fail "Invalid Unicode character"
        _ -> fail "Unknown character literal"

tokenChar :: Char -> Bool
tokenChar c = not (isSpace c || c `elem` ",()[]{}\";@^`~\\")

atom :: Parser Lang
atom = do
    first <- satisfying (\c -> tokenChar c && c /= '\'' && c /= '#')
    rest <- many (satisfying tokenChar)
    let token = first : rest
    case token of
        "nil" -> pure NilLiteral
        "true" -> pure $ BooleanLiteral True
        "false" -> pure $ BooleanLiteral False
        ':' : name | not (null name) -> pure $ Keyword name
        _ -> case readMaybe (stripPlus token) :: Maybe Integer of
            Just n  -> pure $ IntegerLiteral n
            Nothing -> case readMaybe (stripPlus token) :: Maybe Double of
                Just n -> pure (FloatLiteral n)
                Nothing
                    | numeric token || token == ":" -> fail $ "Invalid literal: " ++ token
                    | otherwise                     -> pure $ Symbol token
    where
        stripPlus ('+' : xs) = xs
        stripPlus xs         = xs
        numeric (c : _    ) | isDigit c = True
        numeric (s : c : _)             = s `elem` "+-" && isDigit c
        numeric _                       = False
