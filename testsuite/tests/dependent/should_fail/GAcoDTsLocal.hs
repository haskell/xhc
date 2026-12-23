{-# LANGUAGE GAcoDTs #-}

module GAcoDTsLocal where

bad :: Bool
bad = let hd (make x) = x in make True
