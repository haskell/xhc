module GHC.Parser.String (
  StringLexError (..),
  lexString,
  lexMultilineString,

  -- * StringMeta
  StringMeta (..),
  defaultStrMeta,

  -- * Unicode smart quote helpers
  isDoubleSmartQuote,
  isSingleSmartQuote,
) where

import GHC.Prelude

import Language.Haskell.Syntax.Module.Name
import Language.Haskell.Syntax.Text (HText, shortByteStringToHText)

import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Internal as BS (c2w, unsafeCreateUptoN', w2c)
import qualified Data.ByteString.Short as SBS
import qualified Data.ByteString.Unsafe as BS
import Data.Char (chr, ord)
import Data.Data (Data)
import qualified Data.List as List
import Data.Maybe (listToMaybe)
import Data.Word (Word8)
import Foreign.Ptr (Ptr)
import Foreign.Storable (pokeByteOff)
import GHC.Data.StringBuffer (StringBuffer)
import qualified GHC.Data.StringBuffer as StringBuffer
import GHC.Parser.CharClass (
  hexDigit,
  is_decdigit,
  is_hexdigit,
  is_octdigit,
  is_space,
  octDecDigit,
 )
import GHC.Parser.Errors.Types (LexErr (..))
import GHC.Utils.Panic (panic)

type BufPos = Int
data StringLexError = StringLexError LexErr BufPos
  deriving (Show, Eq)

-- -----------------------------------------------------------------------------
-- Lexing interface

{-
Note [Lexing strings]
~~~~~~~~~~~~~~~~~~~~~

After verifying if a string is lexically valid with Alex, we still need to do
some post processing of the string, namely:
1. Collapse string gaps
2. Resolve escape characters

We do this directly on the UTF-8 bytes of the source buffer, without decoding
them into a String. This works because all characters with a special meaning
(backslashes, escape codes, newlines, ...) are ASCII, and in UTF-8 an ASCII byte
is never part of the encoding of another character. All other bytes are copied
as they are.

* Most strings don't contain any backslash. Then there is nothing to do, and we
  just copy the bytes out of the buffer.

* Otherwise 'resolveEscapes' does both steps in one pass. An escape is never
  shorter than the UTF-8 encoding of the character it stands for (the tightest
  case is "\0", which we encode in two bytes as C0 80), so the output always fits
  into a buffer of the size of the input.

An escape can be lexically valid but out of range, e.g. "\x110000". We need to
report the position of the offending digit, which is simply its offset in the
input.
-}

-- | Process the given number of bytes, which are the contents of a string
-- without its delimiters. See Note [Lexing strings]
lexString :: Int -> StringBuffer -> Either StringLexError HText
lexString len buf
  | hasBackslash content = first (toStringLexError buf) $ resolveEscapes content
  | otherwise            = Right $! StringBuffer.lexemeToText buf len
  where
    content = StringBuffer.lexemeToByteString buf len

-- | An error, and its offset in the bytes that were processed.
type LexErrAt = (Int, LexErr)

toStringLexError :: StringBuffer -> LexErrAt -> StringLexError
toStringLexError buf (offset, e) = StringLexError e (StringBuffer.cur buf + offset)

hasBackslash :: ByteString -> Bool
hasBackslash = BS.elem backslash

backslash :: Word8
backslash = BS.c2w '\\'

is_space_byte :: Word8 -> Bool
is_space_byte = is_space . BS.w2c

-- | Whether a backslash followed by this byte starts a string gap, assuming the
-- string is lexically valid. Gaps may contain Unicode spaces, while no escape
-- code starts with a non-ASCII character.
startsGap :: Word8 -> Bool
startsGap w = is_space_byte w || w >= 0x80

-- | Drop string gaps, and replace escape codes by the character they stand for.
--
-- See Note [Lexing strings]
resolveEscapes :: ByteString -> Either LexErrAt HText
resolveEscapes input =
  case BS.unsafeCreateUptoN' len (go 0 0) of
    (_, Just err)    -> Left err
    (output, Nothing) -> Right $! shortByteStringToHText (SBS.toShort output)
  where
    len = BS.length input

    -- i: offset in the input, o: offset in the output
    go :: Int -> Int -> Ptr Word8 -> IO (Int, Maybe LexErrAt)
    go !i !o !out
      | i >= len = pure (o, Nothing)
      | w == backslash =
          case resolveEscape (BS.unsafeDrop (i + 1) input) of
            EscapeChar c n -> do
              written <- pokeChar out o c
              go (i + 1 + n) (o + written) out
            EscapeEmpty n -> go (i + 1 + n) o out
            EscapeOutOfRange n -> pure (0, Just (i + 1 + n, LexNumEscapeRange))
      | otherwise = pokeByteOff out o w >> go (i + 1) (o + 1) out
      where
        w = BS.unsafeIndex input i

-- | Write a character in Modified UTF-8, and return the number of bytes.
pokeChar :: Ptr Word8 -> Int -> Char -> IO Int
pokeChar out o c
  | x > 0 && x <= 0x7f = put 0 x >> pure 1
  | x <= 0x7ff = do -- includes NUL, see "GHC.Utils.Encoding.UTF8"
      put 0 (0xC0 .|. (x `shiftR` 6))
      put 1 (continuation x)
      pure 2
  | x <= 0xffff = do
      put 0 (0xE0 .|. (x `shiftR` 12))
      put 1 (continuation (x `shiftR` 6))
      put 2 (continuation x)
      pure 3
  | otherwise = do
      put 0 (0xF0 .|. (x `shiftR` 18))
      put 1 (continuation (x `shiftR` 12))
      put 2 (continuation (x `shiftR` 6))
      put 3 (continuation x)
      pure 4
  where
    x = ord c
    continuation y = 0x80 .|. (y .&. 0x3F)
    put i y = pokeByteOff out (o + i) (fromIntegral y :: Word8)

-- -----------------------------------------------------------------------------
-- Escape characters

-- | What follows after a backslash. All numbers are relative to the byte after
-- the backslash.
data Escape
  = EscapeChar !Char !Int  -- ^ character, and the length of its escape code
  | EscapeEmpty !Int       -- ^ length of a string gap or "\&"
  | EscapeOutOfRange !Int  -- ^ offset of the digit that made it too large

-- | Resolve an escape code or string gap, after having just lexed a backslash.
-- Assumes it is valid.
resolveEscape :: ByteString -> Escape
resolveEscape cs = case BS.uncons cs of
  Nothing -> panic "escape character unexpectedly ended"
  Just (w, rest) -> case BS.w2c w of
    '&'  -> EscapeEmpty 1
    'a'  -> EscapeChar '\a' 1
    'b'  -> EscapeChar '\b' 1
    'f'  -> EscapeChar '\f' 1
    'n'  -> EscapeChar '\n' 1
    'r'  -> EscapeChar '\r' 1
    't'  -> EscapeChar '\t' 1
    'v'  -> EscapeChar '\v' 1
    '\\' -> EscapeChar '\\' 1
    '"'  -> EscapeChar '\"' 1
    '\'' -> EscapeChar '\'' 1
    -- escape codes
    'x'  -> parseNum 1 is_hexdigit 16 hexDigit
    'o'  -> parseNum 1 is_octdigit 8 octDecDigit
    c | is_decdigit c -> parseNum 0 is_decdigit 10 octDecDigit
    -- control characters (e.g. '\^M')
    '^' | Just (c, _) <- BSC.uncons rest -> EscapeChar (chr $ ord c - ord '@') 2
    -- long form escapes (e.g. '\NUL')
    _ | Just (esc, n) <- parseLongEscape cs -> EscapeChar esc n
      | startsGap w -> EscapeEmpty (gapLength cs)
    -- shouldn't happen
    c -> panic $ "found unexpected escape character: " ++ show c
  where
    parseNum :: Int -> (Char -> Bool) -> Int -> (Char -> Int) -> Escape
    parseNum start isDigit base toDigit = go start 0
      where
        go !i !x
          | i < BS.length cs, let c = BS.w2c (BS.unsafeIndex cs i), isDigit c =
              let x' = x * base + toDigit c
               in if x' > 0x10ffff then EscapeOutOfRange i else go (i + 1) x'
          | otherwise = EscapeChar (chr x) i

-- | The length of a string gap, given the input after its first backslash.
-- Includes the closing backslash.
gapLength :: ByteString -> Int
gapLength cs = case BS.elemIndex backslash cs of
  Just n -> n + 1
  -- Unreachable since the @gap Alex regex will only match if it ends.
  Nothing -> panic "gap unexpectedly ended"

parseLongEscape :: ByteString -> Maybe (Char, Int)
parseLongEscape cs =
  listToMaybe [(esc, BS.length code) | (code, esc) <- longEscapeCodes, code `BS.isPrefixOf` cs]

longEscapeCodes :: [(ByteString, Char)]
longEscapeCodes = map (first BSC.pack)
  [ ("NUL", '\NUL')
  , ("SOH", '\SOH')
  , ("STX", '\STX')
  , ("ETX", '\ETX')
  , ("EOT", '\EOT')
  , ("ENQ", '\ENQ')
  , ("ACK", '\ACK')
  , ("BEL", '\BEL')
  , ("BS" , '\BS' )
  , ("HT" , '\HT' )
  , ("LF" , '\LF' )
  , ("VT" , '\VT' )
  , ("FF" , '\FF' )
  , ("CR" , '\CR' )
  , ("SO" , '\SO' )
  , ("SI" , '\SI' )
  , ("DLE", '\DLE')
  , ("DC1", '\DC1')
  , ("DC2", '\DC2')
  , ("DC3", '\DC3')
  , ("DC4", '\DC4')
  , ("NAK", '\NAK')
  , ("SYN", '\SYN')
  , ("ETB", '\ETB')
  , ("CAN", '\CAN')
  , ("EM" , '\EM' )
  , ("SUB", '\SUB')
  , ("ESC", '\ESC')
  , ("FS" , '\FS' )
  , ("GS" , '\GS' )
  , ("RS" , '\RS' )
  , ("US" , '\US' )
  , ("SP" , '\SP' )
  , ("DEL", '\DEL')
  ]

-- -----------------------------------------------------------------------------
-- Unicode Smart Quote detection (#21843)

isDoubleSmartQuote :: Char -> Bool
isDoubleSmartQuote = \case
  '“' -> True
  '”' -> True
  _ -> False

isSingleSmartQuote :: Char -> Bool
isSingleSmartQuote = \case
  '‘' -> True
  '’' -> True
  _ -> False

-- -----------------------------------------------------------------------------
-- StringMeta

data StringMeta = StringMeta
  { strMetaMultiline  :: Bool
  , strMetaQualified  :: Maybe HsModuleName
  }
  deriving (Show, Data)

defaultStrMeta :: StringMeta
defaultStrMeta =
  StringMeta
    { strMetaMultiline = False
    , strMetaQualified = Nothing
    }

{- Note [Implementation of QualifiedStrings]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
This Note describes the implementation of the QualifiedStrings extension
from GHC proposal #723 (https://github.com/ghc-proposals/ghc-proposals/blob/master/proposals/0723-qualified-strings.rst).

The extension allows users to prefix a string literal with a module qualifier,
e.g. M."foo" which desugars to M.fromString "foo".

AST representation
------------------
Qualified strings are represented in the Haskell AST using the 'HsQualString'
constructor of 'QualLitVal'.

Lexing & Parsing
----------------
When the lexer encounters a module qualifier followed immediately by a string
(e.g., M."..." or M."""..."""), it parses it as a single unit. The qualifier
is extracted and stored. The parser then constructs 'HsQualLit' with the module
qualifier, and 'HsQualString' with the string content.

Desugaring in renamer
---------------------
GHC.Rename.Expr.rnExpr desugars qualified string expressions using
'mkExpandedExpr' to desugar the expression M."foo" into M.fromString "foo".

GHC.Rename.Pat.rnPatAndThen desugars qualified string patterns using
'mkExpandedPat' to desugar the pattern M."foo" into the view pattern
  ( (M.fromString "foo" ==) -> True )

'HsQualLit'/'QualLitPat' should not exist in any 'HsExpr GhcRn'/'HsPat GhcRn'
values because of this desugaring, so we simply panic in all relevant locations.
We can't simply make these constructors uninhabited
(e.g. 'type instance XQualLitE GhcRn = DataConCantHappen')
because we still need a 'HsExpr GhcRn' to put inside 'mkExpandedExpr'.

Pattern-match overlap checking
------------------------------
Since qualified string patterns are desugared into view patterns, the pattern
match checker needs help to see through the desugaring to determine coverage.

In 'GHC.HsToCore.Pmc.Desugar.desugarPat', we treat qualified strings similarly
to standard string literals for overlap checking, ensuring that
`f M."a" = ...; f M."a" = ...` is detected as redundant.
-}

-- -----------------------------------------------------------------------------
-- Multiline strings

-- | See Note [Multiline string literals]
--
-- Assumes string is lexically valid.
lexMultilineString :: Int -> StringBuffer -> Either StringLexError HText
lexMultilineString len buf
  | hasBackslash content = do
      -- 'stripIndentation' changes the offsets, so look for errors in the
      -- original input first. It does not touch any escape codes, so the
      -- second pass can't fail if this one succeeded.
      _ <- first (toStringLexError buf) $ resolveEscapes content
      case resolveEscapes (stripIndentation content) of
        Right s -> Right s
        Left _ -> panic "unexpected lex error on second pass"
  | otherwise =
      Right $! shortByteStringToHText (SBS.toShort (stripIndentation content))
  where
    content = StringBuffer.lexemeToByteString buf len

-- | Steps 1 to 7 in Note [Multiline string literals]
stripIndentation :: ByteString -> ByteString
stripIndentation =
    rmLastNewline               -- Step 7b
  . rmFirstNewline              -- Step 7a
  . BS.intercalate newline      -- Step 6
  . rmCommonWhitespacePrefix    -- Steps 4 and 5
  . map expandLeadingTabs       -- Step 3
  . splitLines                  -- Step 2
  . collapseGaps                -- Step 1
  where
    newline = BSC.singleton '\n'

    rmFirstNewline s = maybe s id $ BS.stripPrefix newline s
    rmLastNewline s = maybe s id $ BS.stripSuffix newline s

-- | Replace all string gaps by "\&", which is semantically equivalent (#25784).
--
-- Backslashes appear in escape codes and string gaps only. An escape code can
-- itself contain a second backslash, which doesn't start anything, in only two
-- cases: "\\" and "\^\".
collapseGaps :: ByteString -> ByteString
collapseGaps input
  | hasBackslash input = BS.concat (go input)
  | otherwise = input
  where
    go cs = case BS.elemIndex backslash cs of
      Nothing -> [cs]
      Just i ->
        let afterBackslash = BS.drop (i + 1) cs
            keep n = BS.take (i + n) cs : go (BS.drop (i + n) cs)
         in case BSC.unpack (BS.take 2 afterBackslash) of
              '\\' : _ -> keep 2
              ['^', '\\'] -> keep 3
              c : _ | startsGap (BS.c2w c) ->
                BS.take i cs : BSC.pack "\\&" : go (BS.drop (gapLength afterBackslash) afterBackslash)
              _ -> keep 1

-- | Split at all newline characters, treating "\r\n" as one.
splitLines :: ByteString -> [ByteString]
splitLines cs = case BSC.break (`elem` ['\n', '\r', '\f']) cs of
  (line, rest) -> case BSC.uncons rest of
    Nothing -> [line]
    Just ('\r', rest') | Just ('\n', rest'') <- BSC.uncons rest' -> line : splitLines rest''
    Just (_, rest') -> line : splitLines rest'

-- | Expands all tabs in a line, since the lexer will verify that tabs can only
-- appear as leading indentation.
expandLeadingTabs :: ByteString -> ByteString
expandLeadingTabs line
  | BSC.elem '\t' line = BS.concat (go 0 line)
  | otherwise = line
  where
    go !col cs = case BSC.break (== '\t') cs of
      (pre, rest)
        | BS.null rest -> [pre]
        | otherwise ->
            -- Only ASCII characters can precede a tab
            let col' = col + BS.length pre
                fill = 8 - (col' `mod` 8)
             in pre : BSC.replicate fill ' ' : go (col' + fill) (BS.drop 1 rest)

-- | Assumes tabs have already been expanded. The first line is left as it is.
rmCommonWhitespacePrefix :: [ByteString] -> [ByteString]
rmCommonWhitespacePrefix [] = []
rmCommonWhitespacePrefix (firstLine : otherLines) = firstLine : map stripLine otherLines
  where
    isBlank = BS.all is_space_byte
    indentation = BS.length . BS.takeWhile is_space_byte
    commonIndentation = case map indentation (filter (not . isBlank) otherLines) of
      [] -> 0
      n : ns -> List.foldl' min n ns
    stripLine line
      | isBlank line = BS.empty
      | otherwise = BS.drop commonIndentation line

{-
Note [Multiline string literals]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Multiline string literals were added following the acceptance of the
proposal: https://github.com/ghc-proposals/ghc-proposals/pull/569

Multiline string literals are syntax sugar for normal string literals,
with an extra post processing step. This all happens in the Lexer; that
is, the multi-line HsString will contain the post-processed string.
This matches the behavior of the single-line HsString, which contains
the normalized string too (see Note [Literal source text]).

The canonical steps for post processing a multiline string are:
1. Collapse string gaps
2. Split the string by newlines
3. Convert leading tabs into spaces
    * In each line, any tabs preceding non-whitespace characters are replaced with spaces up to the next tab stop
4. Remove common whitespace prefix in every line except the first (see below)
5. If a line contains only whitespace, remove all of the whitespace
6. Join the string back with `\n` delimiters
7a. If the first character of the string is a newline, remove it
7b. If the last character of the string is a newline, remove it
8. Interpret escaped characters

The common whitespace prefix can be informally defined as "The longest
prefix of whitespace shared by all lines in the string, excluding the
first line and any whitespace-only lines".

It's more precisely defined with the following algorithm:

1. Take a list representing the lines in the string
2. Ignore the following elements in the list:
    * The first line (we want to ignore everything before the first newline)
    * Empty lines
    * Lines with only whitespace characters
3. Calculate the longest prefix of whitespace shared by all lines in the remaining list
-}
