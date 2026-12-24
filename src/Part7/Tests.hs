module Part7.Tests where

import Control.Applicative (empty, (<|>))
import Data.Char (isDigit)
import Data.Either (isLeft, isRight)
import qualified Data.Map as Map
import Part7.Lang
import Part7.Parser
import Test.Tasty.HUnit

assertFails :: Parser a -> String -> Assertion
assertFails p input = do
  let got = runParser p input
  assertBool ("expected parse failure for " ++ show input) (isLeft $ runParser p input)

unit_lookupP =
  runParser lookupP "abc" @?= Right ("abc", "abc")

unit_eofP = do
  runParser eofP "" @?= Right ("", ())
  assertFails eofP "abc"

unit_anyCharP = do
  runParser anyCharP "abc" @?= Right ("bc", 'a')
  assertFails anyCharP ""

unit_charP = do
  runParser (charP 'a') "abc" @?= Right ("bc", 'a')
  assertFails (charP 'a') "xbc"
  assertFails (charP 'a') ""

unit_satP = do
  let pred = \c -> (c == 'a') || (c == 'A')
  runParser (satP pred) "abc" @?= Right ("bc", 'a')
  runParser (satP pred) "Abc" @?= Right ("bc", 'A')
  assertFails (satP pred) "xbc"
  assertFails (satP pred) ""

unit_stringP = do
  runParser (stringP "ab") "abc" @?= Right ("c", "ab")
  runParser (stringP "") "abc" @?= Right ("abc", "")
  assertFails (stringP "ab") "xbc"
  assertFails (stringP "abc") "ab"

unit_starP = do
  runParser (starP $ satP (== 'a')) "aaab" @?= Right ("b", "aaa")
  runParser (starP $ satP (== 'x')) "abc" @?= Right ("abc", "")

unit_plusP = do
  runParser (plusP $ satP (== 'a')) "aaab" @?= Right ("b", "aaa")
  assertFails (plusP $ satP (== 'a')) "b"

unit_sepBy = do
  let item = satP (/= ',')
      comma = charP ','
  runParser (sepBy item comma) "a,b,c" @?= Right ("", "abc")
  runParser (sepBy item comma) "abc" @?= Right ("bc", "a")
  runParser (sepBy item comma) "" @?= Right ("", "")

unit_sepBy1 = do
  let item = satP (/= ',')
      comma = charP ','
  runParser (sepBy1 item comma) "a,b" @?= Right ("", "ab")
  runParser (sepBy1 item comma) "abc" @?= Right ("bc", "a")
  assertFails (sepBy1 item comma) ""

unit_optP = do
  runParser (optP 'z' $ satP (== 'a')) "abc" @?= Right ("bc", 'a')
  runParser (optP 'z' $ satP (== 'a')) "xbc" @?= Right ("xbc", 'z')

unit_failP = do
  runParser (failP eofP) "abc" @?= Right ("abc", ())
  assertFails (failP eofP) ""

-- ---------------------------------------------------------------------------
-- Additional tests for Part7.Parser combinators and class laws
-- ---------------------------------------------------------------------------

assertSameOn :: (Eq a) => [String] -> Parser a -> Parser a -> Assertion
assertSameOn inputs p q =
  mapM_
    ( \s ->
        assertBool
          ("different results on " ++ show s)
          (sameOutcome (runParser p s) (runParser q s))
    )
    inputs
  where
    sameOutcome (Left _) (Left _) = True
    sameOutcome (Right x) (Right y) = x == y
    sameOutcome _ _ = False

unit_parser_charFrmP = do
  runParser (charFrmP "abc") "bbb" @?= Right ("bb", 'b')
  runParser (charFrmP "abc") "cba" @?= Right ("ba", 'c')
  assertFails (charFrmP "abc") "x"
  assertFails (charFrmP "abc") ""

unit_parser_strFrmP = do
  runParser (strFrmP ["ab", "cd"]) "abcd" @?= Right ("cd", "ab")
  runParser (strFrmP ["ab", "cd"]) "cdab" @?= Right ("ab", "cd")
  assertFails (strFrmP ["ab", "cd"]) "x"
  assertFails (strFrmP ["ab", "cd"]) ""

unit_parser_timesP = do
  runParser (timesP 0 anyCharP) "abc" @?= Right ("abc", "")
  runParser (timesP 2 anyCharP) "abc" @?= Right ("c", "ab")
  assertFails (timesP 3 anyCharP) "ab"

unit_parser_uptoP = do
  runParser (uptoP 0 anyCharP) "abc" @?= Right ("abc", "")
  runParser (uptoP 2 (charP 'a')) "aaaa" @?= Right ("aa", "aa")
  runParser (uptoP 3 (charP 'a')) "aa" @?= Right ("", "aa")
  runParser (uptoP 3 (charP 'a')) "b" @?= Right ("b", "")

unit_parser_betweenP = do
  runParser (betweenP 2 4 (charP 'a')) "aaaaaa" @?= Right ("aa", "aaaa")
  runParser (betweenP 2 4 (charP 'a')) "aa" @?= Right ("", "aa")
  runParser (betweenP 0 2 (charP 'a')) "a" @?= Right ("", "a")
  assertFails (betweenP 2 4 (charP 'a')) "a"

unit_parser_sepBy_extended = do
  runParser (sepBy (charP 'a') (charP ',')) "a,a,a" @?= Right ("", "aaa")
  runParser (sepBy (charP 'a') (charP ',')) "a," @?= Right ("", "a")
  runParser (sepBy (charP 'a') (charP ',')) "" @?= Right ("", "")
  runParser (sepBy1 (charP 'a') (charP ',')) "a,a," @?= Right ("", "aa")

unit_parser_optPPrime = do
  runParser (optP' (stringP "ab")) "abx" @?= Right ("x", "ab")
  runParser (optP' (stringP "ab")) "ax" @?= Right ("ax", "")

unit_parser_maybeP = do
  runParser (maybeP (charP 'a')) "abc" @?= Right ("bc", Just 'a')
  runParser (maybeP (charP 'a')) "xbc" @?= Right ("xbc", Nothing)

unit_parser_constP = do
  runParser (constP "ab" (42 :: Int)) "abc" @?= Right ("c", 42)
  assertFails (constP "ab" (42 :: Int)) "a"

unit_parser_noneP_voidP = do
  runParser (noneP :: Parser String) "abc" @?= Right ("abc", "")
  runParser (noneP :: Parser [Int]) "abc" @?= Right ("abc", [])
  runParser voidP "abc" @?= Right ("abc", ())

unit_parser_assert = do
  runParser (Part7.Parser.assert True "ok") "abc" @?= Right ("abc", ())
  assertFails (Part7.Parser.assert False "nope") "abc"

unit_parser_appendOperators = do
  runParser (stringP "ab" >>++ stringP "cd") "abcd" @?= Right ("", "abcd")
  runParser (charP 'a' >>: stringP "bc") "abc" @?= Right ("", "abc")
  assertFails (stringP "ab" >>++ stringP "cd") "abc"
  assertFails (charP 'a' >>: stringP "bc") "ax"

unit_parser_failP_additional = do
  runParser (failP (stringP "ab")) "ax" @?= Right ("ax", ())
  assertFails (failP anyCharP) "abc"

unit_parser_functorLaws = do
  let p :: Parser Int
      p = read . (: []) <$> satP isDigit
      f = (+ 1)
      g = (* 2)
  assertSameOn ["123", "x", ""] (fmap id p) p
  assertSameOn ["123", "x", ""] (fmap (g . f) p) (fmap g (fmap f p))
  runParser (fmap (+ 1) p) "7x" @?= Right ("x", 8)
  assertFails (fmap (+ 1) p) "x"

unit_parser_applicativeLaws = do
  let p :: Parser Int
      p = read . (: []) <$> satP isDigit
      q :: Parser Int
      q = read . (: []) <$> satP isDigit
      u :: Parser (Int -> Int)
      u = fmap (+) p
  assertSameOn ["1", "x", ""] (pure id <*> p) p
  assertSameOn ["1", "x", ""] (pure (+ 1) <*> p) (fmap (+ 1) p)
  assertSameOn ["12", "x"] (u <*> pure 2) (pure ($ 2) <*> u)
  assertSameOn
    ["12", "x"]
    (pure (.) <*> pure (+ 1) <*> pure (* 2) <*> p)
    (pure (+ 1) <*> (pure (* 2) <*> p))
  runParser (pure 7) "abc" @?= Right ("abc", 7)
  runParser (fmap (+) p <*> q) "12" @?= Right ("", 3)
  assertFails (fmap (+) p <*> q) "1x"

unit_parser_monadLaws = do
  let p :: Parser Int
      p = read . (: []) <$> satP isDigit
      f :: Int -> Parser Int
      f x = pure (x + 1)
      g :: Int -> Parser Int
      g x = if x > 5 then fail "too big" else pure (x * 2)
      h = g . (+ 1)
  assertSameOn ["", "abc"] (pure 3 >>= f) (f 3)
  assertSameOn ["3", "x", ""] (p >>= pure) p
  assertSameOn ["3", "7", "x", ""] ((p >>= f) >>= g) (p >>= h)
  runParser (p >>= \x -> charP 'x' >> pure (x + 1)) "3x!" @?= Right ("!", 4)
  assertFails (fail "err" >>= f) "abc"
  assertFails (p >>= \_ -> fail "err") "3"

unit_parser_monadFail = do
  assertFails (fail "boom" :: Parser Int) "abc"
  assertFails (fail "" :: Parser Int) ""
  assertFails (charP 'a' >> fail "boom" :: Parser Char) "abc"

unit_parser_alternativeLaws = do
  let a = stringP "ab" :: Parser String
      b = stringP "ac"
      c = stringP "x"
  assertSameOn ["ab", "ac", "x", "zz", ""] (empty <|> a) a
  assertSameOn ["ab", "ac", "x", "zz", ""] (a <|> empty) a
  assertSameOn ["ab", "ac", "x", "zz", ""] ((a <|> b) <|> c) (a <|> (b <|> c))
  runParser (stringP "ab" <|> stringP "ac") "ac!" @?= Right ("!", "ac")
  runParser (stringP "a" <|> stringP "ab") "ab!" @?= Right ("b!", "a")
  assertFails (a <|> b) "zz"

-- ---------------------------------------------------------------------------
-- Tests for Part7.Lang (RON parser) according to the RON specification
-- ---------------------------------------------------------------------------

parseValue :: String -> Either String RonValue
parseValue s = case parse s of
  Left e -> Left e
  Right (Ron _ v) -> Right v

parseWithExtensions :: String -> Either String [String]
parseWithExtensions s = case parse s of
  Left e -> Left e
  Right (Ron exts _) -> Right exts

assertValue :: String -> RonValue -> Assertion
assertValue input expected = do
  let got = parseValue input
  assertBool ("expected " ++ show expected ++ " but got " ++ show got ++ " for " ++ show input) (parseValue input == Right expected)

assertParseSucceeds :: String -> Assertion
assertParseSucceeds input =
  assertBool ("expected successful parse for " ++ show input) (isRight (parseValue input))

assertParseFails :: String -> Assertion
assertParseFails input = do
  let got = parse input
  assertBool ("expected parse failure but got " ++ show got ++ " for " ++ show input) (isLeft (parse input))

unit_ron_whitespace = do
  assertValue "  \n\t true \r\n " (RonBool True)
  assertValue "\n42u8\n" (RonU8 42)
  assertValue ("\x85" ++ "true") (RonBool True)
  assertValue ("\x2028" ++ "true") (RonBool True)
  assertParseFails ("\xA0" ++ "true")

unit_ron_lineComment = do
  assertValue "// comment\n42u8" (RonU8 42)
  assertValue "42u8 // trailing comment\n" (RonU8 42)

unit_ron_blockComments = do
  assertValue "/*x*/ true" (RonBool True)
  assertValue "/**/ true" (RonBool True)
  assertValue "/* comment */ true" (RonBool True)
  assertValue "/* outer /* inner */ end */ true" (RonBool True)

unit_ron_extensions = do
  parseWithExtensions "#![enable(unwrap_newtypes)] 1u8"
    @?= Right ["unwrap_newtypes"]
  parseWithExtensions "#![enable(implicit_some, unwrap_newtypes,)] 1u8"
    @?= Right ["implicit_some", "unwrap_newtypes"]
  parseWithExtensions "#![enable(unwrap_newtypes)] #![enable(implicit_some)] 1u8"
    @?= Right ["unwrap_newtypes", "implicit_some"]
  parseWithExtensions "#![enable( unwrap_newtypes )] 1u8"
    @?= Right ["unwrap_newtypes"]
  assertValue "#![enable(unwrap_newtypes)] 1u8" (RonU8 1)

unit_ron_extensionsInvalid = do
  assertParseFails "#![enable(unknown)] 1u8"
  assertParseFails "#![enable()] 1u8"
  assertParseFails "#![enable(unwrap_newtypes) 1u8"
  assertParseFails "#![enable(unwrap_newtypes,,)] 1u8"

unit_ron_integersSuffixed = do
  assertValue "255u8" (RonU8 255)
  assertValue "65535u16" (RonU16 65535)
  assertValue "4294967295u32" (RonU32 4294967295)
  assertValue "42u64" (RonU64 42)
  assertValue "-5i8" (RonI8 (-5))
  assertValue "5i16" (RonI16 5)
  assertValue "-42i32" (RonI32 (-42))
  assertValue "42i64" (RonI64 42)

unit_ron_integersBases = do
  assertValue "0b1010u8" (RonU8 10)
  assertValue "0o17u16" (RonU16 15)
  assertValue "0xFFu32" (RonU32 255)
  assertValue "0xdeadBEEFu64" (RonU64 3735928559)
  assertValue "1_000_000i32" (RonI32 1000000)
  assertValue "0b1_0_1_0i8" (RonI8 10)

unit_ron_integersSigns = do
  assertValue "+7i16" (RonI16 7)
  assertValue "-7i16" (RonI16 (-7))
  assertValue "-0b101i8" (RonI8 (-5))

unit_ron_unsuffixedInteger =
  case parseValue "42" of
    Left e -> assertFailure ("expected integer literal to parse, got error: " ++ e)
    Right (RonFloat _) ->
      assertFailure "unsuffixed integer must not be parsed as float"
    Right (RonDouble _) ->
      assertFailure "unsuffixed integer must not be parsed as float"
    Right _ -> return ()

unit_ron_floats = do
  assertValue "1.5f64" (RonDouble 1.5)
  assertValue "1.5f32" (RonFloat 1.5)
  assertValue "1.5" (RonFloat 1.5)
  assertValue "1f64" (RonDouble 1.0)
  assertValue "1f32" (RonFloat 1.0)
  assertValue "1e2f64" (RonDouble 100.0)
  assertValue "1.5e2f64" (RonDouble 150.0)
  assertValue "1.f64" (RonDouble 1.0)

unit_ron_floatsSpecial = do
  case parseValue "inf" of
    Right (RonFloat x) -> assertBool "positive inf" (isInfinite x && x > 0)
    other -> assertFailure "expected positive infinity for input \"inf\""
  case parseValue "-inf" of
    Right (RonFloat x) -> assertBool "negative inf" (isInfinite x && x < 0)
    other -> assertFailure "expected negative infinity for input \"-inf\""
  case parseValue "+NaN" of
    Right (RonFloat x) -> assertBool "NaN" (isNaN x)
    Right (RonDouble x) -> assertBool "NaN" (isNaN x)
    other -> assertFailure "expected NaN for input \"+NaN\""

unit_ron_bytes = do
  assertValue "b'a'" (RonU8 97)
  assertValue "b'\\xFF'" (RonU8 255)
  assertValue "b'\\n'" (RonU8 10)
  assertValue "b'\\x41'" (RonU8 65)
  assertValue "b'\\\\'" (RonU8 92)
  assertValue "b'\\''" (RonU8 39)
  assertValue "b'\\0'" (RonU8 0)
  assertParseFails "b'\\u{41}'"
  assertParseFails "b'\233'"

unit_ron_strings = do
  assertValue "\"\"" (RonString "")
  assertValue "\"hello\"" (RonString "hello")
  assertValue "\"привет\"" (RonString "привет")

unit_ron_stringEscapes = do
  assertValue "\"a\\nb\\tc\\\"d\\\\e\"" (RonString "a\nb\tc\"d\\e")
  assertValue "\"\\x41\"" (RonString "A")
  assertValue "\"\\u{41}\"" (RonString "A")
  assertValue "\"\\u{1F600}\"" (RonString "\x1F600")
  assertValue "\"a\\\n    b\"" (RonString "a\nb")
  assertValue "\"a\\\r\n\t b\"" (RonString "a\nb")
  assertValue "\"\\xFF\"" (RonString "\xFF")
  assertParseFails "\"\\u{D800}\""
  assertParseFails "\"\\u{110000}\""

unit_ron_stringRaw = do
  assertParseFails "r\"hello\""
  assertParseFails "r#\"a \"quoted\" backslash \\\"#"
  assertParseFails "r##\"a \"# b\"##"

unit_ron_byteStrings = do
  assertValue "b\"hello\"" (RonByteString "hello")
  assertValue "b\"a\\x41\"" (RonByteString "aA")
  assertParseFails "br\"hello\""
  assertParseFails "br#\"a \"b\" c\"#"

unit_ron_chars = do
  assertValue "'a'" (RonChar 'a')
  assertValue "'\\n'" (RonChar '\n')
  assertValue "'\\''" (RonChar '\'')
  assertValue "'\\x41'" (RonChar 'A')
  assertValue "'\\u{41}'" (RonChar 'A')
  assertValue "'\x1F600'" (RonChar '\x1F600')
  assertParseFails "''"
  assertParseFails "'ab'"
  assertParseFails "'\\\n '"
  assertParseFails "'\\x80'"

unit_ron_bools = do
  assertValue "true" (RonBool True)
  assertValue "false" (RonBool False)

unit_ron_options = do
  assertValue "None" (RonOption Nothing)
  assertValue "Some(1u8)" (RonOption (Just (RonU8 1)))
  assertValue "Some( 1u8 )" (RonOption (Just (RonU8 1)))
  assertValue "Some(1u8,)" (RonOption (Just (RonU8 1)))
  assertValue
    "Some(Some(None))"
    (RonOption (Just (RonOption (Just (RonOption Nothing)))))
  assertParseFails "Some(None"

unit_ron_lists = do
  assertValue "[]" (RonList [])
  assertValue "[1u8, 2u8, 3u8]" (RonList [RonU8 1, RonU8 2, RonU8 3])
  assertValue "[1u8,]" (RonList [RonU8 1])
  assertValue "[[1u8], []]" (RonList [RonList [RonU8 1], RonList []])
  assertParseFails "[1u8 2u8]"
  assertParseFails "[1u8"

unit_ron_listsWhitespace = do
  assertValue "[ 1u8 , 2u8 ]" (RonList [RonU8 1, RonU8 2])
  assertValue "[1u8 ]" (RonList [RonU8 1])

unit_ron_maps = do
  assertValue "{}" (RonMap Map.empty)
  assertValue
    "{\"a\": 1u8, 'b': true}"
    ( RonMap
        ( Map.fromList
            [ (RonString "a", RonU8 1),
              (RonChar 'b', RonBool True)
            ]
        )
    )
  assertValue
    "{\"a\": 1u8, \"a\": 2u8}"
    (RonMap (Map.fromList [(RonString "a", RonU8 2)]))
  assertParseFails "{\"a\" 1u8}"

unit_ron_mapsWhitespace =
  assertValue
    "{ \"a\": 1u8 }"
    (RonMap (Map.fromList [(RonString "a", RonU8 1)]))

unit_ron_mapsTrailingComma =
  assertValue
    "{\"a\": 1u8,}"
    (RonMap (Map.fromList [(RonString "a", RonU8 1)]))

unit_ron_tuples = do
  assertValue "()" (RonTuple [])
  assertValue "(1u8, true)" (RonTuple [RonU8 1, RonBool True])
  assertValue "(1u8,)" (RonTuple [RonU8 1])

unit_ron_tupleWhitespace =
  assertValue "( 1u8, true )" (RonTuple [RonU8 1, RonBool True])

unit_ron_structsNamed = do
  assertValue
    "Vector2(x: 42u8, y: 5u8)"
    ( RonStruct
        "Vector2"
        (Map.fromList [("x", RonU8 42), ("y", RonU8 5)])
    )
  assertValue
    "Vector2 (x: 42u8, y: 5u8)"
    ( RonStruct
        "Vector2"
        (Map.fromList [("x", RonU8 42), ("y", RonU8 5)])
    )
  assertValue
    "(x: 42u8, y: 5u8)"
    ( RonStruct
        ""
        (Map.fromList [("x", RonU8 42), ("y", RonU8 5)])
    )
  assertValue "Empty()" (RonStruct "Empty" Map.empty)
  assertValue
    "Vec2(x: 1u8, y: 2u8,)"
    ( RonStruct
        "Vec2"
        (Map.fromList [("x", RonU8 1), ("y", RonU8 2)])
    )

unit_ron_structsTuple = do
  assertValue
    "TupleStruct(42u8, false)"
    ( RonStruct
        "TupleStruct"
        (Map.fromList [("0", RonU8 42), ("1", RonBool False)])
    )

unit_ron_structsWhitespace = do
  assertValue
    "Vec2( x: 1u8, y: 2u8 )"
    ( RonStruct
        "Vec2"
        (Map.fromList [("x", RonU8 1), ("y", RonU8 2)])
    )

unit_ron_enums = do
  assertValue "Unit" (RonStruct "Unit" Map.empty)
  assertValue
    "Newtype(1u8)"
    ( RonStruct
        "Newtype"
        (Map.fromList [("0", RonU8 1)])
    )
  assertValue
    "Tuple(1u8, \"two\")"
    ( RonStruct
        "Tuple"
        (Map.fromList [("0", RonU8 1), ("1", RonString "two")])
    )
  assertValue
    "Struct(x: 1u8, y: 2u8)"
    ( RonStruct
        "Struct"
        (Map.fromList [("x", RonU8 1), ("y", RonU8 2)])
    )

unit_ron_enumsWhitespace =
  assertValue
    "Struct( x: 1u8, y: 2u8 )"
    ( RonStruct
        "Struct"
        (Map.fromList [("x", RonU8 1), ("y", RonU8 2)])
    )

unit_ron_identifiers = do
  assertValue "Foo_1" (RonStruct "Foo_1" Map.empty)
  assertParseSucceeds "(r#foo.bar: 1u8)"
  assertParseSucceeds "r#foo.bar"
  assertParseFails "(1bad: 1u8)"
  assertParseFails "é"
  assertParseFails "(é: 1u8)"

unit_ron_rangesTo = do
  assertValue
    "..10u8"
    (RonRange (RonRangeExc Nothing (Just (RonU8 10))))
  assertValue
    "..=10u8"
    (RonRange (RonRangeInc Nothing (RonU8 10)))
  assertValue ".." (RonRange (RonRangeExc Nothing Nothing))

unit_ron_rangesFrom = do
  assertValue
    "0u8..=10u8"
    (RonRange (RonRangeInc (Just (RonU8 0)) (RonU8 10)))
  assertValue
    "0u8..10u8"
    (RonRange (RonRangeExc (Just (RonU8 0)) (Just (RonU8 10))))
  assertValue
    "0u8.."
    (RonRange (RonRangeExc (Just (RonU8 0)) Nothing))

unit_ron_commentsInsideList =
  assertValue "[1u8, // comment\n 2u8]" (RonList [RonU8 1, RonU8 2])

unit_ron_invalidInputs = do
  assertParseFails ""
  assertParseFails "   "
  assertParseFails "true false"
  assertParseFails "[1u8}"
  assertParseFails "\"unterminated"
  assertParseFails "b'a"
  assertParseFails "/* unterminated"
  assertParseFails "None("
  assertParseFails "1f16"
  assertParseFails "0b2u8"
  assertParseFails "0o8u8"
  assertParseFails "300u8"
  assertParseFails "-1u8"
  assertParseFails "(,)"

unit_ron_specExample =
  assertValue
    "( field_name: 3.4, b: 'b', )"
    ( RonStruct
        ""
        ( Map.fromList
            [ ("field_name", RonFloat 3.4),
              ("b", RonChar 'b')
            ]
        )
    )
