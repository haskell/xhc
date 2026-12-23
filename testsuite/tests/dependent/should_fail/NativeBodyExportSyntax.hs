-- Without DependentTypes, an export list cannot export a function body.
module NativeBodyExportSyntax (f (..)) where

f :: Int -> Int
f x = x
