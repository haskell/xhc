-- | Compile-time settings
module GHC.Settings.Constants where

import GHC.Prelude

import GHC.Settings.Config

hiVersion :: Integer
-- Increment the suffix whenever the binary interface format changes.
-- See Note [Extension tags in interfaces] in GHC.Iface.Flags.
-- Version 106 stores a fingerprint of the declaration evidence after
-- the field directory pointer. See Note [Declaration evidence in interfaces]
-- in GHC.Iface.Binary.
-- Version 106 also rejects earlier interfaces that could mark a partial
-- function as total because an imported COMPLETE pragma hid a missing case.
-- See Note [COMPLETE dependencies in shared coverage] in GHC.HsToCore.Pmc.Solver.
hiVersion = read (cProjectVersionInt ++ cProjectPatchLevel ++ "106") :: Integer

-- All pretty arbitrary:

mAX_TUPLE_SIZE :: Int
mAX_TUPLE_SIZE = 64 -- Should really match the number
                    -- of decls in GHC.Tuple

mAX_CTUPLE_SIZE :: Int   -- Constraint tuples
mAX_CTUPLE_SIZE = 64     -- Should match the number of decls in GHC.Classes

mAX_SUM_SIZE :: Int
mAX_SUM_SIZE = 64        -- Should match the number of decls in GHC.Internal.Types

-- | Default maximum depth for both class instance search and type family
-- reduction. See also #5395.
mAX_REDUCTION_DEPTH :: Int
mAX_REDUCTION_DEPTH = 200

-- | Default maximum constraint-solver iterations
-- Typically there should be very few
mAX_SOLVER_ITERATIONS :: Int
mAX_SOLVER_ITERATIONS = 4

-- | In case of loopy quantified constraints constraints,
--   how many times should we allow superclass expansions
--   Should be less than mAX_SOLVER_ITERATIONS
--   See Note [Expanding Recursive Superclasses and ExpansionFuel]
mAX_QC_FUEL :: Int
mAX_QC_FUEL = 3

-- | In case of loopy wanted constraints,
--   how many times should we allow superclass expansions
--   Should be less than mAX_GIVENS_FUEL
-- See Note [Expanding Recursive Superclasses and ExpansionFuel]
mAX_WANTEDS_FUEL :: Int
mAX_WANTEDS_FUEL = 1

-- | In case of loopy given constraints,
--   how many times should we allow superclass expansions
--   Should be less than max_SOLVER_ITERATIONS
-- See Note [Expanding Recursive Superclasses and ExpansionFuel]
mAX_GIVENS_FUEL :: Int
mAX_GIVENS_FUEL = 3

wORD64_SIZE :: Int
wORD64_SIZE = 8

-- Size of float in bytes.
fLOAT_SIZE :: Int
fLOAT_SIZE = 4

-- Size of double in bytes.
dOUBLE_SIZE :: Int
dOUBLE_SIZE = 8

tARGET_MAX_CHAR :: Int
tARGET_MAX_CHAR = 0x10ffff
