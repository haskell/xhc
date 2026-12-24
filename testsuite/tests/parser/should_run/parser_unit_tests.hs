import GHC.Data.StringBuffer (stringToStringBuffer)
import qualified GHC.Data.StringBuffer as StringBuffer (StringBuffer (..))
import GHC.Parser.Errors.Types (LexErr (..))
import GHC.Parser.String (StringLexError (..), lexString, lexMultilineString)
import Language.Haskell.Syntax.Text (packHText)

import qualified Control.Exception as E
import Control.Monad (forM_, unless)

main :: IO ()
main = do
  forM_ tests $ \(testName, test) -> do
    result <- E.try test
    case result of
      Right () -> pure ()
      Left (e :: E.SomeException)
        | Just e' <- E.asyncExceptionFromException e -> do
            E.throwIO (e' :: E.AsyncException)
        | otherwise -> do
            putStrLn $ ">>> FAIL: " ++ testName
            putStrLn $ E.displayException e

{----- Test infrastructure -----}

data TestFailure = TestFailure String
  deriving (Show)

instance E.Exception TestFailure where
  displayException (TestFailure msg) = "Test failure:\n" ++ msg

testFailure :: String -> IO a
testFailure = E.throwIO . TestFailure

shouldBe :: (Eq a, Show a) => a -> a -> IO ()
shouldBe actual expected =
  unless (actual == expected) $
    testFailure $
      "Got:      " ++ show actual ++ "\n" ++
      "Expected: " ++ show expected

type TestCase = (String, IO ())

testCase :: String -> IO () -> TestCase
testCase = (,)

{----- Tests -----}

tests :: [TestCase]
tests = concat
  [ stringTests
  ]

-- | Unit tests for GHC.Parser.String
stringTests :: [TestCase]
stringTests = concat
  [ escapedBackslashTests
  , escapeCodeTests
  , escapeRangeTests
  ]
  where
    withBuf f s = let buf = stringToStringBuffer s in f (StringBuffer.len buf) buf

    -- Test all situations where backslashes can appear in escape characters (#25937)
    escapedBackslashTests =
      [ testCase label $ do
          withBuf lexStr input `shouldBe` Right (packHText output)
      | (lexLabel, lexStr) <- [("strings", lexString), ("multiline strings", lexMultilineString)]
      , (label, input, output) <-
          [ ( "escaped backslashes in " ++ lexLabel ++ " not mistaken for string gaps"
            , [' ', '\\', '\\', ' ', '\\', '\\', ' ']
            , " \\ \\ "
            )
          , ( "escaped \\FS in " ++ lexLabel ++ " not mistaken for beginning of string gap"
            , ['\\', '^', '\\']
            , "\FS"
            )
          , ( "escaped \\FS in " ++ lexLabel ++ " not mistaken for unterminated string gap"
            , ['\\', '^', '\\', ' ']
            , "\FS "
            )
          , ( "escaped \\FS in " ++ lexLabel ++ " does not collapse mistaken string gap"
            , ['\\', '^', '\\', ' ', '\\', 'n']
            , "\FS \n"
            )
          ]
      ]

    -- Escape codes whose encoding is as long as they are, multi-byte
    -- characters around escape codes, and gaps between escape codes
    escapeCodeTests =
      [ testCase (show input ++ " in " ++ lexLabel) $
          withBuf lexStr input `shouldBe` Right (packHText output)
      | (lexLabel, lexStr) <- [("strings", lexString), ("multiline strings", lexMultilineString)]
      , (input, output) <-
          [ ("\\0\\0", "\0\0")
          , ("\\127\\128\\2047\\2048", "\127\128\2047\2048")
          , ("\\xD800\\xffff\\x10000\\x10ffff", "\xD800\xffff\x10000\x10ffff")
          , ("\955\\955\x1F600\\n", "\955\955\x1F600\n")
          , ("\\SO\\&H\\SOH", "\SO\&H\SOH")
          , ("\\SO\\  \\H", "\SO\&H")
          , ("\\1\\ \n \\2", "\1\&2")
          ]
      ]

    -- The error has to point to the digit that makes the number too large
    escapeRangeTests =
      [ testCase (show input ++ " in " ++ lexLabel) $
          withBuf lexStr input `shouldBe` Left (StringLexError LexNumEscapeRange pos)
      | (lexLabel, lexStr) <- [("strings", lexString), ("multiline strings", lexMultilineString)]
      , (input, pos) <-
          [ ("\\1114112", 7)
          , ("\\x110000", 7)
          , ("\955\n  \\n\\o4200000", 15)
          ]
      ]
