module Part7.Tests where

import Control.Applicative (Alternative (..))
import Control.Monad (ap)
import Data.Either (isLeft)
import qualified Part7.Lang as L
import Part7.Parser
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

type TestParser a = Fun String (Either String (String, a))

toParser :: TestParser a -> Parser a
toParser = Parser . applyFun

type IntFunction = Fun Int Int

type Continuation = Fun Int (TestParser Int)

infix 4 ====

(====) :: (Eq a, Show a) => Parser a -> Parser a -> Property
p ==== q = property $ \s -> runParser p s === runParser q s

prop_functor_identity :: TestParser Int -> Property
prop_functor_identity x = fmap id p ==== p
    where
        p = toParser x

prop_functor_composition :: TestParser Int -> IntFunction -> IntFunction -> Property
prop_functor_composition x (Fun _ f) (Fun _ g) = fmap (f . g) p ==== fmap f (fmap g p)
    where
        p = toParser x

prop_applicative_identity :: TestParser Int -> Property
prop_applicative_identity x = (pure id <*> p) ==== p
    where
        p = toParser x

prop_applicative_homomorphism :: IntFunction -> Int -> Property
prop_applicative_homomorphism (Fun _ f) x = (pure f <*> pure x) ==== pure (f x)

prop_applicative_interchange :: TestParser IntFunction -> Int -> Property
prop_applicative_interchange x y = (u <*> pure y) ==== (pure ($ y) <*> u)
    where
        u = applyFun <$> toParser x

prop_applicative_composition :: TestParser IntFunction -> TestParser IntFunction -> TestParser Int -> Property
prop_applicative_composition x y z = (pure (.) <*> u <*> v <*> w) ==== (u <*> (v <*> w))
    where
        u = applyFun <$> toParser x
        v = applyFun <$> toParser y
        w = toParser z

prop_functor_applicative :: IntFunction -> TestParser Int -> Property
prop_functor_applicative (Fun _ f) x = fmap f p ==== (pure f <*> p)
    where
        p = toParser x

prop_applicative_monad :: TestParser IntFunction -> TestParser Int -> Property
prop_applicative_monad x y = (u <*> v) ==== ap u v
    where
        u = applyFun <$> toParser x
        v = toParser y

prop_monad_left_identity :: Int -> Continuation -> Property
prop_monad_left_identity x (Fun _ f) = (pure x >>= k) ==== k x
    where
        k = toParser . f

prop_monad_right_identity :: TestParser Int -> Property
prop_monad_right_identity x = (p >>= pure) ==== p
    where
        p = toParser x

prop_monad_associativity :: TestParser Int -> Continuation -> Continuation -> Property
prop_monad_associativity x (Fun _ f) (Fun _ g) = ((p >>= k) >>= h) ==== (p >>= (\a -> k a >>= h))
    where
        p = toParser x
        k = toParser . f
        h = toParser . g

prop_alternative_left_identity :: TestParser Int -> Property
prop_alternative_left_identity x = (empty <|> p) ==== p
    where
        p = toParser x

prop_alternative_right_identity :: TestParser Int -> Property
prop_alternative_right_identity x = (p <|> empty) ==== p
    where
        p = toParser x

prop_alternative_associativity :: TestParser Int -> TestParser Int -> TestParser Int -> Property
prop_alternative_associativity x y z = ((p <|> q) <|> r) ==== (p <|> (q <|> r))
    where
        p = toParser x
        q = toParser y
        r = toParser z

prop_monadFail_left_zero :: String -> Continuation -> Property
prop_monadFail_left_zero msg (Fun _ f) = (fail msg >>= k) ==== fail msg
    where
        k = toParser . f

unit_primitives = do
    runParser eofP "" @?= Right ("", ())
    assertBool "not eof" (isLeft (runParser eofP "x"))
    runParser anyCharP "abc" @?= Right ("bc", 'a')
    assertBool "missing character" (isLeft (runParser anyCharP ""))
    runParser (charP 'a') "ab" @?= Right ("b", ())
    assertBool "character mismatch" (isLeft (runParser (charP 'a') "b"))
    runParser (stringP "ab") "abc" @?= Right ("c", ())
    runParser (stringP "") "abc" @?= Right ("abc", ())
    assertBool "string mismatch" (isLeft (runParser (stringP "ab") "ax"))
    runParser (stringP "ab" <|> stringP "ac") "ac!" @?= Right ("!", ())
    runParser (fail "message" :: Parser ()) "abc" @?= Left "message"
    runParser ((fail "message" :: Parser Char) >>= charP) "abc" @?= Left "message"

unit_combinators = do
    runParser (sepBy anyCharP (charP ',')) "a,b,c" @?= Right ("", "abc")
    runParser (sepBy (charP 'a') (charP ',')) "" @?= Right ("", [])
    assertBool "empty sepBy1" (isLeft (runParser (sepBy1 (charP 'a') (charP ',')) ""))
    runParser (sepBy1 (charP 'a') (charP ',')) "a,a!" @?= Right ("!", [(), ()])
    runParser (optional 'x' anyCharP) "" @?= Right ("", 'x')
    runParser (optional 'x' anyCharP) "ab" @?= Right ("b", 'a')
    runParser (many (charP 'a')) "aab" @?= Right ("b", [(), ()])

unit_clojure = do
    L.parse " ; comment\n ," @?= Right (L.program [])
    L.parse "(defn square [x] (* x x))"
        @?= Right
            ( L.program
                [ L.List
                    [ L.Symbol "defn",
                      L.Symbol "square",
                      L.Vector [L.Symbol "x"],
                      L.List [L.Symbol "*", L.Symbol "x", L.Symbol "x"]
                    ]
                ]
            )
    L.parse "{:answer 42 :ok true :missing nil}"
        @?= Right
            ( L.program
                [ L.Map
                    [ (L.Keyword "answer", L.IntegerLiteral 42),
                      (L.Keyword "ok", L.BooleanLiteral True),
                      (L.Keyword "missing", L.NilLiteral)
                    ]
                ]
            )
    L.parse "'foo #{1 2} @state"
        @?= Right
            ( L.program
                [L.Quote (L.Symbol "foo"), L.Set [L.IntegerLiteral 1, L.IntegerLiteral 2], L.Deref (L.Symbol "state")]
            )
    L.parse "`(~x ~@xs)"
        @?= Right
            ( L.program
                [L.SyntaxQuote (L.List [L.Unquote (L.Symbol "x"), L.UnquoteSplicing (L.Symbol "xs")])]
            )
    L.parse "^:private x #_ (ignored) -12 +3 1.5"
        @?= Right
            ( L.program
                [L.Metadata (L.Keyword "private") (L.Symbol "x"), L.IntegerLiteral (-12), L.IntegerLiteral 3, L.FloatLiteral 1.5]
            )
    L.parse "\"hello\\n\\\"world\\\"\" \\newline \\a"
        @?= Right
            ( L.program
                [L.StringLiteral "hello\n\"world\"", L.CharacterLiteral '\n', L.CharacterLiteral 'a']
            )
    L.parse "#(+ % 1) #'square"
        @?= Right
            ( L.program
                [L.AnonymousFunction [L.Symbol "+", L.Symbol "%", L.IntegerLiteral 1], L.VarQuote (L.Symbol "square")]
            )
    L.parse "\"\\u03bb\" \\u03bb"
        @?= Right
            ( L.program
                [L.StringLiteral "λ", L.CharacterLiteral 'λ']
            )

unit_clojure_errors =
    mapM_
        rejects
        ["(", "[1)", "{:x}", "\"unfinished", "\"bad\\q\"", "\"\\uXYZW\"", "1abc", "foo )", "'", "#_", "#unknown", ":"]
    where
        rejects source = assertBool ("Must reject " ++ show source) (isLeft $ L.parse source)
