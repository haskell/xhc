-- Roadmap card visible-kind-applications: a visible kind application P1 @Bool True in a type.
-- Expected: this module compiles.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module RoadmapVisibleKindApplications where

data P1 (a :: k) = MkP1

type K = P1 @Bool True

x :: K
x = MkP1
