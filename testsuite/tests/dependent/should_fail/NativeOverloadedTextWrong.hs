{-# LANGUAGE DependentTypes, OverloadedStrings #-}
module NativeOverloadedTextWrong where

import Data.Text (Text)
import Data.Type.Equality ((:~:)(Refl))

wrong :: ("hello" :: Text) :~: ("world" :: Text)
wrong = Refl
