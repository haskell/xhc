-- Clone the global package database. In the copy, ghc-internal has only
-- interface files: its import directory is a private copy of its
-- interfaces, and it has no library directories.
module Main (main) where

import Control.Monad (forM_, unless)
import Data.Char (isSpace)
import Data.List (isPrefixOf, isSuffixOf)
import System.Directory
import System.Environment (getArgs)
import System.FilePath (takeDirectory, takeExtension, (</>))
import System.Process (readProcess)

-- | Replace every occurrence of a substring.
replace :: String -> String -> String -> String
replace old new = go
  where
    go [] = []
    go s@(c : cs)
      | old `isPrefixOf` s = new ++ go (drop (length old) s)
      | otherwise = c : go cs

-- | Group lines into fields. A field is a line and its continuation
-- lines, which start with a space or a tab.
fields :: [String] -> [[String]]
fields [] = []
fields (l : ls) = (l : more) : fields rest
  where
    (more, rest) = span continues ls
    continues (c : _) = c == ' ' || c == '\t'
    continues [] = False

-- | Test if a field has the given name.
named :: String -> [String] -> Bool
named name (l : _) = (name ++ ":") `isPrefixOf` l
named _ [] = False

-- | Split a field value into paths. A path can be in double quotes.
paths :: String -> [String]
paths s = case dropWhile isSpace s of
  "" -> []
  '"' : rest -> let (p, rest') = break (== '"') rest in p : paths (drop 1 rest')
  rest -> let (p, rest') = break isSpace rest in p : paths rest'

-- | List the files below a directory, relative to that directory.
filesBelow :: FilePath -> IO [FilePath]
filesBelow dir = do
  entries <- listDirectory dir
  concat
    <$> mapM
      ( \e -> do
          isDir <- doesDirectoryExist (dir </> e)
          if isDir then map (e </>) <$> filesBelow (dir </> e) else pure [e]
      )
      entries

main :: IO ()
main = do
  [libdir, ghcPkg, outDir] <- getArgs
  let originalDb = libdir </> "package.conf.d"
      copyDb = outDir </> "db"
      interfaces = outDir </> "interfaces"
  createDirectoryIfMissing True copyDb
  createDirectoryIfMissing True interfaces
  pkgroot <- canonicalizePath libdir
  interfacesAbs <- canonicalizePath interfaces
  registrations <- filter (".conf" `isSuffixOf`) <$> listDirectory originalDb
  [internal] <- pure (filter ("ghc-internal-" `isPrefixOf`) registrations)
  forM_ registrations $ \registration -> do
    contents <- replace "${pkgroot}" pkgroot <$> readFile (originalDb </> registration)
    contents' <-
      if registration /= internal
        then pure contents
        else do
          let fs = fields (lines contents)
          importDirs : _ <- pure (filter (named "import-dirs") fs)
          forM_ (paths (drop (length "import-dirs:") (unlines importDirs))) $ \path -> do
            his <- filter ((`elem` [".hi", ".dyn_hi"]) . takeExtension) <$> filesBelow path
            forM_ his $ \hi -> do
              let dest = interfaces </> hi
              exists <- doesFileExist dest
              unless exists $ do
                createDirectoryIfMissing True (takeDirectory dest)
                copyFile (path </> hi) dest
          let edit f
                | named "import-dirs" f = ["import-dirs: \"" ++ interfacesAbs ++ "\""]
                | any (`named` f) ["library-dirs", "library-dirs-static", "dynamic-library-dirs", "bytecode-library-dirs"] = [""]
                | otherwise = f
          pure (unlines (concatMap edit fs))
    writeFile (copyDb </> registration) contents'
  _ <- readProcess ghcPkg ["--package-db=" ++ copyDb, "recache"] ""
  pure ()
