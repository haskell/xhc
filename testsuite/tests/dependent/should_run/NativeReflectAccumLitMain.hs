-- Run the proof in NativeReflectAccumLit. Compilation alone does not force the
-- returned equality proof in a non-total language.
module Main (main) where

import NativeReflectAccumLit (E (..), fieldsLemma)

printProof :: E -> IO ()
printProof e = print (fieldsLemma e)

main :: IO ()
main = mapM_ printProof [C, S C, S (S C)]
