{-# LANGUAGE DataKinds, DependentTypes, GADTs, OverloadedRecordDot, RecordWildCards, TypeOperators #-}
module Main where

import Control.Exception (RecSelError, evaluate, try)
import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (Refl))
import DependentRecordMultiWitnessProv

makeTagVec :: () -> TagVec
makeTagVec () = MkTagVec { tvVec = VCons 10 (VCons 20 VNil), tvLen = S (S Z), tvTag = True }

matchTagVecOutOfOrder :: TagVec -> (Bool, Int, [Int])
matchTagVecOutOfOrder MkTagVec { tvVec = v, tvTag = t, tvLen = n } = (t, natToInt n, vecToList v)

matchGridRecWildcards :: GridRec -> (Bool, Int, Int, Int, [[Int]], [Char])
matchGridRecWildcards MkGridRec {..} =
  (grTag, natToInt grRows, grMid, natToInt grCols, gridToLists grGrid, vecToList grRow)

matchGridRecOutOfOrder :: GridRec -> (Int, Int, [[Int]])
matchGridRecOutOfOrder MkGridRec { grGrid = g, grCols = c, grRows = r } =
  (natToInt r, natToInt c, gridToLists g)

-- Dependent client function on imported strict multi-witness record.
clientZipStrict :: foreach (s :: StrictMulti) -> Grid (smRows s) (smCols s) -> [[(Int, Int)]]
clientZipStrict (MkStrictMulti _ _ _ _ _ g) other = sameShapeZipGrid g other

clientZipStrictCon :: foreach (s :: StrictMultiCon) -> Grid (smcRows s) (smcCols s) -> [[(Int, Int)]]
clientZipStrictCon (SMA _ _ _ g) other = sameShapeZipGrid g other
clientZipStrictCon (SMB _ _ g _) other = sameShapeZipGrid g other

-- Type-level checks across module boundary.
clientTvLen :: tvLen ('MkTagVec False Z VNil) :~: Z
clientTvLen = Refl

clientMrRowsA :: mrRows ('MRA True (S Z) Z (GCons VNil GNil)) :~: S Z
clientMrRowsA = Refl

clientMrColsB :: mrCols ('MRB (S (S Z)) Z GNil 'z') :~: S (S Z)
clientMrColsB = Refl

clientMxLen :: mxLen ('MXWithout True (S Z)) :~: S Z
clientMxLen = Refl

-- 7. Dependent match over mixed lazy records with GADT, IO, and newtype witness.
zipVecSum :: Vec n Int -> Vec n Int -> Int
zipVecSum VNil         VNil         = 0
zipVecSum (VCons x xs) (VCons y ys) = x + y + zipVecSum xs ys

sameSGrid :: SGrid r c -> SGrid r c -> [[Int]]
sameSGrid g1 g2 = sgridToLists g1 ++ sgridToLists g2

mixedGadtSum :: foreach (r :: MixedGadt) -> Vec (mgLen r) Int -> Int
mixedGadtSum (MGA _ v) xs = zipVecSum v xs
mixedGadtSum (MGB _ e) xs = sum (vecToList e) + sum (vecToList xs)

mixedIOSum :: foreach (r :: MixedIO) -> Vec (mioLen r) Int -> Int
mixedIOSum (MIOA _ v) xs = zipVecSum v xs
mixedIOSum (MIOB _ _) xs = sum (vecToList xs)

mixedNewtypeRows :: foreach (r :: MixedNewtype) -> SGrid (mnSize r) (mnSize r) -> [[Int]]
mixedNewtypeRows (MNA _ g1) g2 = sameSGrid g1 g2
mixedNewtypeRows (MNB _)    g2 = sgridToLists g2

main :: IO ()
main = case (tvLenPromoted, grRowsPromoted, grColsPromoted, clientTvLen, clientMrRowsA, clientMrColsB, clientMxLen) of
  (Refl, Refl, Refl, Refl, Refl, Refl, Refl) -> do
    -- 1. Non-first single witness: construction, selectors, dot, pattern matching, updates.
    let tv0 = makeTagVec ()
        tv1 = (makeTagVec ()) { tvTag = False }
        tv2 = tv0 { tvVec = mapVec (+ 1) (tvVec tv0) }
        tv3 = tv0 { tvLen = Z, tvVec = VNil }
        lazyLen :: Nat
        lazyLen = undefined
        tv0Lazy = MkTagVec True lazyLen undefined
        tvLazy = tv0Lazy { tvLen = tvLen tv0Lazy }
    print (tvTag tv0, natToInt tv0.tvLen, vecToList tv0.tvVec)
    print (matchTagVecOutOfOrder tv1)
    print (zipWithTagVec tv2 (mapVec (* 2) (tvVec tv2)))
    print (tvTag tv3, natToInt (tvLen tv3), vecToList (tvVec tv3), tvLazy `seq` True)

    -- 2. Multi-witness record: out-of-order construction, patterns, selectors, partial & full updates.
    let g2x2 = GCons (VCons 1 (VCons 2 VNil)) (GCons (VCons 3 (VCons 4 VNil)) GNil)
        gr0  = MkGridRec
                 { grGrid = g2x2
                 , grCols = S (S Z)
                 , grRow  = VCons 'a' (VCons 'b' VNil)
                 , grMid  = 99
                 , grRows = S (S Z)
                 , grTag  = True
                 }
        gr1 = gr0 { grTag = False, grMid = 100 }
        gr2 = gr0 { grGrid = mapGrid (* 10) (grGrid gr0) }
        -- Partial witness update: replace grCols and grGrid, keeping grRows and grRow lazily!
        grLazyRow = gr0 { grRow = undefined }
        grKeepRows = grLazyRow { grCols = S Z, grGrid = replicateGrid (grRows grLazyRow) (S Z) 7 }
        -- Partial witness update: replace grRows, grGrid, grRow, keeping grCols!
        grKeepCols = gr0 { grRows = S Z, grGrid = replicateGrid (S Z) (grCols gr0) 5, grRow = VCons 'z' VNil }
        -- Full witness update replacing both witnesses.
        grEmpty = gr0 { grRows = Z, grCols = Z, grGrid = GNil, grRow = VNil }
        -- Provably equal grRows + new grCols reusing grRow lazily.
        grSameRows = grLazyRow { grRows = grRows grLazyRow, grCols = Z, grGrid = replicateGrid (grRows grLazyRow) Z 0 }
    print (matchGridRecWildcards gr1)
    print (matchGridRecOutOfOrder gr2)
    print (zipWithGridRec gr0 (mapGrid (* 10) (grGrid gr0)))
    print (zipWithGridRecNamed gr0 (mapGrid (* 10) (grGrid gr0)))
    print (grKeepRows.grTag, natToInt grKeepRows.grRows, natToInt grKeepRows.grCols, gridToLists grKeepRows.grGrid)
    print (natToInt grKeepCols.grRows, natToInt grKeepCols.grCols, gridToLists grKeepCols.grGrid, vecToList grKeepCols.grRow)
    print (grEmpty.grTag, grEmpty.grMid, natToInt grEmpty.grRows, natToInt grEmpty.grCols, gridToLists grEmpty.grGrid)
    print (natToInt grSameRows.grRows, natToInt grSameRows.grCols, gridToLists grSameRows.grGrid)

    -- 3. Grouped multi-witness syntax.
    let gg = MkGroupedGrid { ggGrid = GCons (VCons 42 VNil) GNil, ggCols = S Z, ggRows = S Z }
    print (natToInt (ggRows gg), natToInt (ggCols gg), gridToLists (ggGrid gg))

    -- 4. Parameterized multi-witness & type-variable witness.
    let pr0 :: PolyRec Int Int
        pr0 = MkPolyRec { prGrid = PGCons (VCons 1 VNil) PGNil, prCols = S Z, prRows = S Z, prMeta = 7 }
        pr1 :: PolyRec String Int
        pr1 = pr0 { prMeta = "meta" }
        pr2 :: PolyRec String String
        pr2 = pr1 { prGrid = mapPGrid show (prGrid pr1) }
        pr3 :: PolyRec String Bool
        pr3 = pr2 { prRows = Z, prCols = Z, prGrid = PGNil }
        vw  = MkVarWit { vwPrf = Proxy, vwKey = S Z, vwTag = True }
        vwSame = vw { vwKey = vwKey vw }
    print (prMeta pr1, pgridToLists (prGrid pr2), prMeta pr3, pgridToLists (prGrid pr3), vwTag vwSame, natToInt (vwKey vwSame))

    -- 5. Multi-constructor shared multi-witness records (different field orders).
    let mra = MRA True (S Z) (S Z) (GCons (VCons 3 VNil) GNil)
        mrb = MRB (S Z) (S Z) (GCons (VCons 4 VNil) GNil) 'k'
        mraUpd = mra { mrRows = Z, mrCols = Z, mrGrid = GNil }
        mrbUpd = mrb { mrRows = Z, mrCols = Z, mrGrid = GNil }
        mraTag = mra { mrTag = False }
    print (zipMultiRec mra (mrGrid mra), zipMultiRec mrb (mrGrid mrb))
    print (mrTag mraUpd, gridToLists (mrGrid mraUpd), mrExtra mrbUpd, gridToLists (mrGrid mrbUpd), mrTag mraTag)
    missExtra <- try @RecSelError (evaluate (mrExtra mra))
    print (either (const True) (const False) missExtra)

    -- 6. Multi-constructor partial witness use.
    let mpa = MPA (S Z) (S Z) (GCons (VCons 9 VNil) GNil)
        mpb = MPB (S Z) Z (VCons 8 VNil)
    print (natToInt (mpRows mpa), natToInt (mpCols mpa), gridToLists (mpGrid mpa))
    print (natToInt (mpRows mpb), natToInt (mpCols mpb), vecToList (mpVec mpb))
    missGrid <- try @RecSelError (evaluate (gridToLists (mpGrid mpb)))
    print (either (const True) (const False) missGrid)

    -- 7. Mixed lazy records: non-first witness, GADT field, IO field, newtype witness.
    let mx1 = MXWith True (S Z) (VCons 11 VNil)
        mx2 = MXWithout True (S Z)
        mx1' = mx1 { mxTag = False }
        mx2' = mx2 { mxTag = False }
        mga = MGA (S Z) (VCons 12 VNil)
        mgb = MGB Z VNil
        act = pure () :: IO ()
        mioa = MIOA (S Z) (VCons 13 VNil)
        miob = MIOB Z act
        mna = MNA (MkSize (S Z)) (SGCons (VCons 14 VNil) SGNil)
        mnb = MNB (MkSize Z)
    print (mxTag mx1', natToInt (mxLen mx1'), vecToList (mxVec mx1'))
    print (mxTag mx2', natToInt (mxLen mx2'))
    missMxVec <- try @RecSelError (evaluate (vecToList (mxVec mx2)))
    print (either (const True) (const False) missMxVec)
    print (natToInt (mgLen mga), vecToList (mgVec mga), natToInt (mgLen mgb), vecToList (mgExtra mgb))
    print (mixedGadtSum mga (mgVec mga), mixedGadtSum mgb VNil)
    mioAct miob
    print (natToInt (mioLen mioa), vecToList (mioVec mioa), natToInt (mioLen miob))
    print (mixedIOSum mioa (mioVec mioa), mixedIOSum miob VNil)
    print (sgridToLists (mnGrid mna), case mnSize mnb of MkSize n -> natToInt n)
    print (mixedNewtypeRows mna (mnGrid mna), mixedNewtypeRows mnb SGNil)

    -- 8. Strict / unpacked non-first & multi-witness records across module boundary.
    let sm0 = MkStrictMulti (10, True) () (S Z) 20 (S (S Z)) (GCons (VCons 1 (VCons 2 VNil)) GNil)
        sm1 = sm0 { smAuto = 21 }
        sm2 = sm0 { smCols = S Z, smGrid = replicateGrid (smRows sm0) (S Z) 9 }
        sma = SMA 5 (S Z) (S Z) (GCons (VCons 6 VNil) GNil)
        smb = SMB (S Z) (S Z) (GCons (VCons 7 VNil) GNil) True
    print (zipStrictMulti sm0 (smGrid sm0))
    print (clientZipStrict sm1 (smGrid sm1), smAuto sm1)
    print (natToInt (smRows sm2), natToInt (smCols sm2), gridToLists (smGrid sm2))
    print (zipStrictMultiCon sma (smcGrid sma), clientZipStrictCon sma (smcGrid sma))
    print (zipStrictMultiCon smb (smcGrid smb), clientZipStrictCon smb (smcGrid smb))

    -- 9. L10 x L11: lifted newtype multi-witness record.
    let nm0 = MkNewtypeMulti { nmGrid = SGCons (VCons 3 VNil) SGNil, nmCols = MkSize (S Z), nmRows = MkSize (S Z), nmTag = True }
        nm1 = nm0 { nmTag = False }
        nm2 = nm0 { nmRows = MkSize Z, nmCols = MkSize Z, nmGrid = SGNil }
    print (nmTag nm1, sgridToLists (nmGrid nm1), nmTag nm2, sgridToLists (nmGrid nm2))

    -- 10. Nested dependent pattern match on non-first witness record.
    let tvEmptyF = MkTagVec False Z VNil
    print (inspectTagVec (MkTagVec True Z VNil) VNil, inspectTagVec tvEmptyF (tvVec tvEmptyF), inspectTagVec tv0 (tvVec tv0))
