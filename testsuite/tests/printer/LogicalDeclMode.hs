{-# LANGUAGE Logical #-}

module LogicalDeclMode where

loop :: {- Applies to the whole declaration. -} %P Bool
loop = loop

logical :: %L Bool %P -> Bool
logical _ = True

plain :: Bool -> Bool
plain x = x

inner :: Bool %P -> Bool
inner _ = True

first, second :: %P Bool
first = second
second = first
