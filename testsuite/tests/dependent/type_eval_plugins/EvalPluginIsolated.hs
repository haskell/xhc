{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -fplugin=EvalPlugin -fplugin-opt=EvalPlugin:decline #-}
module EvalPluginIsolated where

import EvalPluginCase (Selected)

-- EvalPluginCase needs the identity rule to compile in this same session.
-- This module selects decline for the same application.
flag :: Selected True
flag = True
