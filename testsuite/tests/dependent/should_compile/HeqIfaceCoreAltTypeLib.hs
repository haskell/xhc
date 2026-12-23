{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeOperators #-}
{-# OPTIONS_GHC -O0 -fexpose-all-unfoldings -fno-omit-interface-pragmas #-}

module HeqIfaceCoreAltTypeLib (heqDict) where

import Data.Type.Equality ((:~~:)(..), type (~~))

heqDict :: forall a b (x :: a) (y :: b). (x ~~ y) => x :~~: y
heqDict = HRefl
