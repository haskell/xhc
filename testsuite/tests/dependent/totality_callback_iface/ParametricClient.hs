module ParametricClient (importedStep) where

import VisitProvider (Tree(..), scan)

importedStep :: Tree -> Bool
importedStep Leaf = True
importedStep t@(Branch xs) = scan importedStep t xs
