module Main (main) where

import Control.Monad (forM_, when)
import Data.List (intercalate, permutations, sort)
import System.Directory
import System.Environment (getArgs)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process

-- | Join the groups that occur in the order, in that order.
ordered :: [(Char, String)] -> String -> String
ordered groups order = unwords [g | key <- order, Just g <- [lookup key groups]]

-- | Write a provider with one constructor for each order of the prefix
-- groups, and a reader that applies and matches each constructor.
sources :: FilePath -> FilePath -> IO ()
sources provider reader = do
  writeFile (provider </> "Provider.hs") $
    "{-# LANGUAGE DependentTypes, ExplicitForAll, GADTs, LinearTypes, RequiredTypeArguments #-}\n"
      ++ "module Provider (T(..)) where\n\n"
      ++ "data T a b c where\n"
      ++ concat declarations
  writeFile (reader </> "Main.hs") $
    "{-# LANGUAGE ExplicitNamespaces, GADTs, RequiredTypeArguments #-}\n"
      ++ "{-# LANGUAGE TypeAbstractions, TypeApplications #-}\n"
      ++ "module Main where\n\n"
      ++ "import Provider\n\n"
      ++ "make :: Double -> [T Double Char ()]\n"
      ++ "make x = ["
      ++ intercalate ",\n          " applications
      ++ "]\n\n"
      ++ "observe :: T a b c -> Bool\n"
      ++ concat patterns
      ++ "\nmain :: IO ()\n"
      ++ "main = do\n"
      ++ "  let finite = map observe (make 3)\n"
      ++ "      nan = map observe (make (0 / 0))\n"
      ++ "  print (length finite, and finite, or nan)\n"
  where
    constructors =
      [ (label ++ order, ordered groups order, order)
      | (label, field) <- [("Linear", "a %1 ->"), ("Ordinary", "a ->")]
      , let groups = [('C', "Eq a =>"), ('F', field), ('I', "forall c."), ('R', "forall b ->")]
      , order <- sort (permutations "CFIR")
      ]
    declarations =
      ["  " ++ name ++ " :: forall a. " ++ signature ++ " T a b c\n" | (name, signature, _) <- constructors]
    applications =
      [ name ++ " @Double " ++ ordered [('F', "x"), ('I', "@()"), ('R', "(type Char)")] order
      | (name, _, order) <- constructors
      ]
    patterns =
      [ "observe (" ++ name ++ " " ++ ordered [('F', "x"), ('R', "(type _)")] order ++ ") = x == x\n"
      | (name, _, order) <- constructors
      ]

-- | Run a command in a directory. Fail if the command fails.
run :: FilePath -> FilePath -> [String] -> IO ()
run dir cmd args = do
  (_, _, _, p) <- createProcess (proc cmd args) {cwd = Just dir}
  code <- waitForProcess p
  when (code /= ExitSuccess) $ ioError (userError (cmd ++ " failed: " ++ show code))

main :: IO ()
main = do
  [compiler, libdir] <- getArgs
  work <- makeAbsolute "GadtPrefixSourceOrder.work"
  removePathForcibly work
  forM_ ["-O0", "-O2"] $ \optimization -> do
    let provider = work </> optimization </> "provider"
        reader = work </> optimization </> "reader"
        ghc args =
          ["-B" ++ libdir, "-v0", optimization, "-package-env", "-", "-i", "-i."]
            ++ ["-dcore-lint", "-dstg-lint", "-fomit-interface-pragmas", "-fno-write-if-simplified-core"]
            ++ args
    createDirectoryIfMissing True provider
    createDirectory reader
    sources provider reader
    run provider compiler (ghc ["-c", "Provider.hs"])
    copyFile (provider </> "Provider.hi") (reader </> "Provider.hi")
    run reader compiler (ghc ["-c", "Main.hs"])
    run reader compiler (ghc ["Main.o", provider </> "Provider.o", "-o", "test"])
    run reader (reader </> "test") []
