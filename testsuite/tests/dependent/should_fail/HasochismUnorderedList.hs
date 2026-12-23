{-# LANGUAGE DependentTypes #-}
module HasochismUnorderedList where

import HasochismOrderedList

-- The second element must be at least one.
wrong :: OList 'Bot 'Top
wrong = S Z :< Z :< ONil
