{-# LANGUAGE CPP #-}
{-# LANGUAGE DependentTypes #-}

module OptimizedSourceEqProvider (tag (..), singleton (..)) where

#ifdef CHANGE_TAG
{-# NOINLINE [1] tag #-}
{-# RULES "tag/changed" [~1] forall b. tag b = False #-}
#endif

tag :: Bool -> Bool
tag False = True
tag True = False

singleton :: Maybe Bool -> [Bool]
singleton (Just f) = [tag f]
singleton Nothing = []
