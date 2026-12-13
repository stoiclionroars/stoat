-- | The rule for integer literals (decisions S018). Terms, for @-1_000_i64@:
--
-- * __literal__: numeral + optional suffix, @1_000_i64@; it has no sign, since
--   @-@ is an operator that the parser folds into the literal
-- * __sign__: the @-@ in front, in a signed text such as a future :toInt receives
-- * __numeral__: the number as written, @1_000@: a digit first, no leading zero
--   (@0@ alone is fine), each __digit separator__ @_@ between two digits
-- * __suffix__: @i64@, the only one; one @_@ may stand before it
-- * __magnitude__: the value of the numeral, never negative, 1000
-- * __value__: the sign applied to the magnitude, -1000; must fit in i64
--
-- Pure, so the lexer, the parser and a future :toInt share one definition.
module Stoat.IntegerLiteral
  ( IntegerError (..)
  , parseInteger
  , magnitudeOf
  , checkI64Range
  , minimumI64
  , maximumI64
  ) where

import Data.Char (isDigit)
import Data.List (isSuffixOf)

-- | Why a text is not a valid integer literal.
data IntegerError
  = Malformed   -- ^ breaks the form (E0008 in the lexer)
  | OutOfRange  -- ^ well formed, but outside i64 (E0009 in the parser, after the sign)
  deriving (Eq, Show)

-- | The smallest i64, -2^63.
minimumI64 :: Integer
minimumI64 = -(2 ^ (63 :: Int))

-- | The largest i64, 2^63 - 1.
maximumI64 :: Integer
maximumI64 = 2 ^ (63 :: Int) - 1

-- | The value of a signed text, as a future :toInt receives it: an optional
-- '-', then a literal. The sign is applied before the range check, because
-- the i64 bounds differ in magnitude: |min| = 2^63, max = 2^63 - 1.
parseInteger :: String -> Either IntegerError Integer
parseInteger text = do
  value <- case text of
    '-' : literal -> do
      magnitude <- magnitudeOf literal
      Right (negate magnitude)                    -- "-5": the literal after '-', negated
    _             -> magnitudeOf text             -- "5": the whole text is the literal
  checkI64Range value

-- | The value itself if it fits in i64, else OutOfRange. The parser calls it
-- after applying the sign (E0009).
checkI64Range :: Integer -> Either IntegerError Integer
checkI64Range value
  | value < minimumI64 || value > maximumI64 = Left OutOfRange
  | otherwise                                = Right value

-- | The magnitude of a literal (numeral + optional suffix, no sign), or
-- Malformed: "1_000_i64" -> 1000. The range is not checked here: the lexer
-- calls this, and only the parser knows the sign (|i64 min| = 2^63 is valid).
magnitudeOf :: String -> Either IntegerError Integer
magnitudeOf literal = numeralValue (withoutSuffix literal)

-- | A literal without its suffix i64 and the one '_' allowed before it,
-- which leaves the numeral: "36_i64" -> "36", "36i64" -> "36", "36" -> "36".
withoutSuffix :: String -> String
withoutSuffix literal
  | "_i64" `isSuffixOf` literal = take (length literal - 4) literal
  | "i64" `isSuffixOf` literal  = take (length literal - 3) literal
  | otherwise                   = literal

-- | The magnitude of a numeral, or Malformed. A numeral starts with a digit,
-- has no leading zero ("0" alone is fine), and each '_' sits between two
-- digits; the separators are removed before reading: "1_000" -> 1000.
numeralValue :: String -> Either IntegerError Integer
numeralValue numeral = case numeral of
  '0' : _ : _ -> Left Malformed            -- leading zero: "007", "00", "0_1"
  first : _ ->
    if isDigit first
      then do
        digits <- digitsWithoutSeparators numeral
        Right (read digits)
      else Left Malformed                  -- "_1", "-5", "+5", "abc"
  [] -> Left Malformed                     -- "": no digits at all

-- | The numeral without its separators, or Malformed if a character is not a
-- digit or a '_' is not followed by a digit: "1_000" -> "1000"; "36_",
-- "1__0", "36abc" -> Malformed. The caller has checked the first character.
digitsWithoutSeparators :: String -> Either IntegerError String
digitsWithoutSeparators numeral = case numeral of
  [] -> Right []                                   -- end of the text: nothing left to check
  '_' : next : rest ->
    if isDigit next
      then digitsWithoutSeparators (next : rest)   -- drop the '_', go on from the digit after it
      else Left Malformed                          -- "1__0", "36_x": '_' not followed by a digit
  character : rest ->
    if isDigit character
      then do
        digits <- digitsWithoutSeparators rest
        Right (character : digits)                 -- keep the digit, in front of the rest
      else Left Malformed                          -- "36abc"; also "36_": '_' with nothing after it
