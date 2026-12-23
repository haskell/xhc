{-# LANGUAGE DependentTypes #-}
module PublicTableBootImportFailBoot where

import PublicTableBootImportFailMid (checkBoot)

data BootTag = B0 | B1 | BS BootTag

useMid :: BootTag -> Bool -> Bool
useMid = checkBoot
