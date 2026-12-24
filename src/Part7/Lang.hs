{-# LANGUAGE LambdaCase #-}

module Part7.Lang where

import Control.Applicative ((<**>), (<|>))
import Control.Monad (join, liftM2)
import Data.Char (isAlpha, isAlphaNum, isAscii, isDigit, isHexDigit, isOctDigit, isSpace, ord)
import Data.Functor (($>))
import Data.Int (Int16, Int32, Int64, Int8)
import Data.Map (Map, fromList)
import Data.Word (Word16, Word32, Word64, Word8)
import GHC.Char (chr)
import GHC.Float (double2Float)
import Part7.Parser
import Prelude hiding (map)

data Lang = Ron [String] RonValue
  deriving (Eq, Show)

data RonRange
  = RonRangeExc (Maybe RonValue) (Maybe RonValue)
  | RonRangeInc (Maybe RonValue) RonValue
  deriving (Eq, Ord, Show)

data RonValue
  = RonU8 Word8
  | RonU16 Word16
  | RonU32 Word32
  | RonU64 Word64
  | RonI8 Int8
  | RonI16 Int16
  | RonI32 Int32
  | RonI64 Int64
  | RonFloat Float
  | RonDouble Double
  | RonBool Bool
  | RonOption (Maybe RonValue)
  | RonRange RonRange
  | RonList [RonValue]
  | RonTuple [RonValue]
  | RonMap (Map RonValue RonValue)
  | RonStruct String (Map String RonValue)
  | RonString String
  | RonByteString String
  | RonChar Char
  deriving (Eq, Ord, Show)

ron :: Parser Lang
ron = liftM2 Ron (ws *> optP' extensions) (ws *> value <* ws <* eofP)

ws :: Parser ()
ws = starP (ws_single <|> comment) >> voidP
  where
    ws_single = satP isSpace >> voidP

    comment = (stringP "//" >> no_newline >> stringP "\n" >> voidP) <|> (stringP "/*" >> nested_block_comment >> stringP "*/" >> voidP)

    nested_block_comment :: Parser ()
    nested_block_comment = starP (failP (strFrmP ["/*", "*/"]) *> anyCharP) *> optP' (stringP "/*" *> nested_block_comment *> stringP "*/" *> nested_block_comment)
    no_newline = starP $ satP (/= '\n')

comma :: Parser ()
comma = ws >> charP ',' >> ws >> voidP

extensions :: Parser [String]
extensions = join <$> starP (stringP "#" *> ws *> stringP "!" *> ws *> stringP "[" *> ws *> extensions_inner <* ws <* stringP "]" <* ws)
  where
    extensions_inner = stringP "enable" *> ws *> stringP "(" *> ws *> sepBy1 extension_name comma <* optP' comma <* ws <* stringP ")"
    extension_name = strFrmP ["unwrap_newtypes", "implicit_some", "unwrap_variant_newtypes", "explicit_struct_names"]

value :: Parser RonValue
value = range <|> float <|> integer <|> byte <|> string <|> byte_string <|> char <|> bool <|> option <|> list <|> map <|> tuple <|> struct <|> enum_variant

digit :: Parser Char
digit = satP isDigit

digit_binary :: Parser Char
digit_binary = satP $ \x -> x == '0' || x == '1'

digit_octal :: Parser Char
digit_octal = satP isOctDigit

digit_hexadecimal :: Parser Char
digit_hexadecimal = satP isHexDigit

number :: Parser RonValue
number = integer <|> byte <|> float

integer :: Parser RonValue
integer = suffixed
  where
    unsigned_general pref dig = stringP pref >>++ plusP (dig <* starP (charP '_'))

    unsigned_binary = unsigned_general "0b" digit_binary
    unsigned_octal = unsigned_general "0o" digit_octal
    unsigned_hexadecimal = unsigned_general "0x" digit_hexadecimal
    unsigned_decimal = unsigned_general "" digit
    unsigned = unsigned_binary <|> unsigned_octal <|> unsigned_hexadecimal <|> unsigned_decimal

    sign = stringP "-" <|> (optP' $ stringP "+" $> "")
    signed = sign >>++ unsigned

    suffixed =
      signed
        <**> ( constP "u8" (RonU8 . read')
                 <|> constP "u16" (RonU16 . read')
                 <|> constP "u32" (RonU32 . read')
                 <|> constP "u64" (RonU64 . read')
                 <|> constP "i8" (RonI8 . read')
                 <|> constP "i16" (RonI16 . read')
                 <|> constP "i32" (RonI32 . read')
                 <|> constP "i64" (RonI64 . read')
                 <|> return (RonU32 . read')
             )
      where
        read' :: (Num n, Read n) => String -> n
        read' ('0' : 'b' : t) = foldl (\a d -> (if d == '1' then 1 else 0) + a * 2) 0 t
        read' x = read x

byte :: Parser RonValue
byte = stringP "b'" *> (toU8 <$> byte_content) <* stringP "'"
  where
    byte_content = ascii_without_apostrophe_or_backslash <|> (stringP "\\" *> (escape_ascii <|> escape_byte))
    ascii_without_apostrophe_or_backslash = satP $ \c -> isAscii c && c /= '\\' && c /= '\''

    toU8 = RonU8 . fromInteger . toInteger . ord

float :: Parser RonValue
float = (read <$> float_body <**> float_optsuffix) <|> (read <$> (sign >>++ float_int) <**> float_suffix)
  where
    sign = stringP "-" <|> (optP' $ stringP "+" $> "")

    float_body = sign >>++ (constP "inf" "Infinity" <|> stringP "NaN" <|> float_num)
    float_num = ((float_std <|> float_frac) >>++ optP' float_exp) <|> (float_int >>++ float_exp)

    float_std = float_int >>++ charP '.' >>: optP "0" float_int
    float_int = plusP (digit <* starP (charP '_'))
    float_frac = return "0" >>++ charP '.' >>: float_int

    float_exp = charFrmP "eE" >>: sign >>++ (starP (charP '_') *> float_int)
    float_suffix = constP "f64" (RonDouble) <|> constP "f32" (RonFloat . double2Float)
    float_optsuffix = float_suffix <|> return (RonFloat . double2Float)

string :: Parser RonValue
string = RonString <$> string_std
  where
    string_std = charP '"' *> starP (unicode_without_double_quotation_marks_or_backslash <|> string_escape) <* charP '"'

string_escape :: Parser Char
string_escape = charP '\\' *> (escape_ascii <|> escape_byte <|> escape_unicode <|> escape_line)

escape_ascii :: Parser Char
escape_ascii =
  ( constP "\'" '\''
      <|> constP "\"" '"'
      <|> constP "\\" '\\'
      <|> constP "n" '\n'
      <|> constP "r" '\r'
      <|> constP "t" '\t'
      <|> constP "0" '\0'
  )

escape_byte :: Parser Char
escape_byte = do
  charP 'x'
  c <- parse <$> (timesP 2 digit_hexadecimal)
  assert (isAscii c) "Character is not ASCII"
  return c
  where
    parse a = chr $ read $ "0x" ++ a

escape_unicode :: Parser Char
escape_unicode = stringP "u{" *> (parse <$> betweenP 1 6 digit_hexadecimal) <* stringP "}"
  where
    parse a = chr $ read $ "0x" ++ a

escape_line :: Parser Char
escape_line = strFrmP ["\n", "\r\n"] *> starP (strFrmP ["\t", "\n", "\r", " "]) >> return '\n'

byte_string :: Parser RonValue
byte_string = RonByteString <$> byte_string_std
  where
    byte_string_std = stringP "b\"" *> starP (unicode_without_double_quotation_marks_or_backslash <|> string_escape) <* charP '"'

char :: Parser RonValue
char = RonChar <$> (charP '\'' *> (unicode_without_apostrophe_or_backslash <|> char_escape) <* charP '\'')

char_escape :: Parser Char
char_escape = charP '\\' *> (escape_ascii <|> escape_byte <|> escape_unicode)

unicode_without_double_quotation_marks_or_backslash = satP $ \c -> c /= '\\' && c /= '\"'

unicode_without_apostrophe_or_backslash = satP $ \c -> c /= '\\' && c /= '\''

bool :: Parser RonValue
bool = RonBool <$> (constP "true" True <|> constP "false" False)

option :: Parser RonValue
option = RonOption <$> (constP "None" Nothing <|> Just <$> option_some)
  where
    option_some :: Parser RonValue
    option_some = stringP "Some" *> ws *> stringP "(" *> ws *> value <* optP () comma <* ws <* stringP ")"

range :: Parser RonValue
range = RonRange <$> (range_inclusive <|> range_exclusive)
  where
    range_inclusive = liftM2 (RonRangeInc) (maybeP number) (stringP "..=" *> number)
    range_exclusive = liftM2 (RonRangeExc) (maybeP number) (stringP ".." *> maybeP number)

list :: Parser RonValue
list = stringP "[" *> ws *> (RonList <$> sepBy value comma) <* ws <* stringP "]"

map :: Parser RonValue
map = stringP "{" *> ws *> (RonMap . fromList <$> sepBy map_entry comma) <* ws <* stringP "}"
  where
    map_entry = liftM2 (,) value (ws *> stringP ":" *> ws *> value)

tupleImpl :: Parser [RonValue]
tupleImpl = stringP "(" *> ws *> sepBy value comma <* ws <* stringP ")"

namedTupleImpl :: Parser [(String, RonValue)]
namedTupleImpl = stringP "(" *> ws *> sepBy namedField comma <* ws <* stringP ")"
  where
    namedField = liftM2 (,) (ident <* ws) (charP ':' *> ws *> value)

tuple :: Parser RonValue
tuple = RonTuple <$> tupleImpl

struct :: Parser RonValue
struct = liftM2 RonStruct (optP' ident) (fromList <$> (struct_tuple <|> struct_named))
  where
    struct_tuple = zip (show <$> [0 ..]) <$> (ws *> tupleImpl)
    struct_named = ws *> namedTupleImpl

enum_variant :: Parser RonValue
enum_variant = liftM2 RonStruct ident (fromList <$> (enum_variant_tuple <|> enum_variant_named <|> enum_variant_unit))
  where
    enum_variant_unit = return []
    enum_variant_tuple = zip (show <$> [0 ..]) <$> (ws *> tupleImpl)
    enum_variant_named = ws *> namedTupleImpl

ident :: Parser String
ident = ident_raw <|> ident_std
  where
    ident_std = ident_std_first >>: starP ident_std_rest
    ident_std_first = xid_start <|> charP '_'
    ident_std_rest = xid_continue
    ident_raw = stringP "r#" >>++ plusP ident_raw_rest
    ident_raw_rest = ident_std_rest <|> charFrmP ".+-"

    xid_start = satP isAlpha
    xid_continue = satP $ \c -> isAlphaNum c || c == '_'

parse :: String -> Either String Lang
parse s = snd <$> runParser ron s
