{-# LANGUAGE DependentTypes #-}

-- Standard Prelude functions and Num Int operations carry verified totality
-- verdicts when ghc-internal and base are built with -fwrite-totality.
module TotalityBaseVerdicts where

{-# TOTAL addOne #-}
addOne :: Int -> Int
addOne x = x + 1

{-# TOTAL applyAdd #-}
applyAdd :: Int -> Int -> Int
applyAdd x y = (+) x $ y

{-# TOTAL arithInt #-}
arithInt :: Int -> Int -> Int
arithInt x y = negate ((x + y) * (x - y))

{-# TOTAL composeNot #-}
composeNot :: Bool -> Bool
composeNot b = (not . id) (const b ())

{-# TOTAL boolOps #-}
boolOps :: Bool -> Bool -> Bool
boolOps a b = (a && not b) || b

{-# TOTAL maybeOrZero #-}
maybeOrZero :: Maybe Int -> Int
maybeOrZero = maybe 0 addOne

{-# TOTAL eitherAdd #-}
eitherAdd :: Either Int Int -> Int
eitherAdd = either addOne (addOne . negate)

{-# TOTAL revList #-}
revList :: [a] -> [a]
revList xs = reverse $ xs
