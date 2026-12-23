{-# LANGUAGE LogicalTypes #-}
{-# OPTIONS_GHC -Wno-orphans -Wno-inline-rule-shadowing #-}
module SystemDENamedLogicalResultRule () where

import SystemDENamedLogicalResultProvider (Nat(..), ruleTarget)

{-# RULES "bad/ruleTarget" ruleTarget Zero = error "rewritten" #-}
