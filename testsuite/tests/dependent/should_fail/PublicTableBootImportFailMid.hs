{-# LANGUAGE DependentTypes #-}
module PublicTableBootImportFailMid (checkBoot (..)) where

import {-# SOURCE #-} PublicTableBootImportFailBoot (BootTag (..))

checkBoot :: BootTag -> Bool -> Bool
checkBoot B0 b = b
checkBoot B1 b = b
checkBoot (BS t) b = checkBoot t b
