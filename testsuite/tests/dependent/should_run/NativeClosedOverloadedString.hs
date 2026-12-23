{-# LANGUAGE DependentTypes, OverloadedStrings #-}
module Main (main) where

import Data.Proxy (Proxy(..))
import Data.Text (Text, pack, unpack (..))
import Data.Type.Equality ((:~:)(Refl))
import GHC.TypeLits (Symbol)
import NativeClosedOverloadedStringLib (Spelling(..), retainsSurrogate (..))

text :: unpack "\NULλ\x1F642\xD800\&e\x0301"
        :~: ("\NULλ\x1F642\xFFFD\&e\x0301" :: String)
text = Refl

spelling :: retainsSurrogate "\xD800" :~: 'True
spelling = Refl

textIndex :: Proxy ("hello" :: Text)
textIndex = Proxy

textMatchesPack :: pack "λ" :~: ("λ" :: Text)
textMatchesPack = Refl

spellingIndex :: ("ab" :: Spelling) :~: 'Spelling "ba"
spellingIndex = Refl

symbol :: Proxy ("λ" :: Symbol)
symbol = Proxy

main :: IO ()
main = case (text, spelling, textIndex, textMatchesPack, spellingIndex, symbol) of
  (Refl, Refl, Proxy, Refl, Refl, Proxy) -> print True
