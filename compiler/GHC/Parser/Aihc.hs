{-# LANGUAGE GHC2021, ImplicitPrelude #-}

-- | The configuration of the vendored aihc-parser.
--
-- aihc-parser defines this type in a module that needs megaparsec, which is
-- not a boot package. This module gives it to the vendored flat parser (see
-- @utils/vendor-aihc-parser.sh@) without megaparsec.
module GHC.Parser.Aihc
  ( ParserConfig (..),
    defaultConfig,
  )
where

import GHC.Parser.Aihc.Syntax (Extension)

data ParserConfig = ParserConfig
  { parserSourceName :: FilePath,
    parserExtensions :: [Extension]
  }
  deriving (Eq, Show)

-- | The source name is @\"\<input\>\"@ and no extension is on.
defaultConfig :: ParserConfig
defaultConfig = ParserConfig {parserSourceName = "<input>", parserExtensions = []}
