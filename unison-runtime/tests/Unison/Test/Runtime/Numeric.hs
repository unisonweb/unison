-- | The numeric array operations against a reference model written from
-- docs/design/numeric.md (docs/design/numerics/plan.md, M0).
--
-- The model ('Model') is the doc's definitions translated literally, over
-- lists, generic in the combining function. It is the oracle: kernels are
-- compared with it bit for bit, except that any two NaNs are equal, since
-- numeric.md lets a NaN's sign and payload differ between targets.
module Unison.Test.Runtime.Numeric (test) where

import Control.Monad (forM_, unless)
import Data.Bits (shiftR, xor, (.&.))
import Data.Word (Word64)
import EasyTest
import GHC.Float (castDoubleToWord64, castWord64ToDouble)
import Unison.Runtime.PrimitiveArray qualified as P
import Unison.Runtime.PrimitiveArray.Kernels qualified as K
import Unison.Runtime.PrimitiveArray.Ops qualified as Ops

test :: Test ()
test =
  scope "numeric" $
    tests
      [ scope "model" modelTests,
        scope "kernels" kernelTests,
        scope "sorting" sortTests
      ]

-- * The model

-- | reduce z f, numeric.md "The order of reduce".
reduceModel :: a -> (a -> a -> a) -> [a] -> a
reduceModel z f xs0 = rounds (replicate 8 z) xs0
  where
    lanes2 = zipWith f
    -- tree(1, i) is the vector at i; tree(2k, i) = f(tree(k, i), tree(k, i + 8k))
    tree 1 xs = take 8 xs
    tree k xs = lanes2 (tree h xs) (tree h (drop (8 * h) xs)) where h = k `div` 2
    rounds acc xs
      | length (take 128 xs) == 128 = rounds (lanes2 acc (tree 16 xs)) (drop 128 xs)
      | otherwise = down acc xs [8, 4, 2, 1]
    down acc xs [] = finish acc xs
    down acc xs (k : ks)
      | length (take (8 * k) xs) == 8 * k = down (lanes2 acc (tree k xs)) (drop (8 * k) xs) ks
      | otherwise = down acc xs ks
    finish [a0, a1, a2, a3, a4, a5, a6, a7] xs =
      foldl' f (f (f (f a0 a4) (f a2 a6)) (f (f a1 a5) (f a3 a7))) xs
    finish _ _ = error "reduceModel: eight lanes"

-- | scan z f, inclusive, numeric.md "The order of scan".
scanModel :: a -> (a -> a -> a) -> [a] -> [a]
scanModel z f = blocks z
  where
    blocks c xs
      | length (take 8 xs) == 8 =
          let p0 = take 8 xs
              at ps j = ps !! j
              p1 = [if odd j then f (at p0 (j - 1)) (at p0 j) else at p0 j | j <- [0 .. 7]]
              p2 =
                [ if j `elem` [2, 3]
                    then f (at p1 1) (at p1 j)
                    else
                      if j `elem` [6, 7]
                        then f (at p1 5) (at p1 j)
                        else at p1 j
                | j <- [0 .. 7]
                ]
              p3 = [if j >= 4 then f (at p2 3) (at p2 j) else at p2 j | j <- [0 .. 7]]
              outs = map (f c) p3
           in outs ++ blocks (last outs) (drop 8 xs)
      | otherwise = drop 1 (scanl f c xs)

-- * Properties the doc states, checked of the model

-- | Not associative, not commutative.
mix :: Word64 -> Word64 -> Word64
mix a b = a * 1000003 + b

modelTests :: Test ()
modelTests =
  tests
    [ scope "reduce of an associative, commutative f is a left fold" $
        forM_ [0 .. 600] \n -> do
          let xs = map fromIntegral (take n (lcg 3)) :: [Word64]
          expectEqual (foldl' (+) 0 xs) (reduceModel 0 (+) xs),
      scope "reduce of fewer than 8 is the left fold from z combined with itself" $
        forM_ [0 .. 7] \n -> do
          let xs = take n (lcg 5)
              zz = mix (mix (mix 7 7) (mix 7 7)) (mix (mix 7 7) (mix 7 7))
          expectEqual (foldl' mix zz xs) (reduceModel 7 mix xs),
      scope "scan of an associative f is the left scan" $
        forM_ [0 .. 300] \n -> do
          let xs = take n (lcg 9)
          expectEqual (drop 1 (scanl (+) 0 xs)) (scanModel 0 (+) xs),
      scope "scan never reorders: with a free monoid it is the left scan" $
        forM_ [0 .. 100] \n -> do
          let xs = map (: []) [0 .. n - 1] :: [[Int]]
          expectEqual (drop 1 (scanl (++) [] xs)) (scanModel [] (++) xs)
    ]

-- * Kernels against the model

-- | Pseudo-random words.
lcg :: Word64 -> [Word64]
lcg = drop 1 . iterate (\s -> s * 6364136223846793005 + 1442695040888963407)

-- | Floats, many of them the hard ones: signed zeros, infinities, NaNs of
-- several payloads and both signs, subnormals, huge and tiny values.
floats :: Word64 -> [Double]
floats seed = zipWith pick (lcg seed) (lcg (seed + 1))
  where
    pick r s = case r `shiftR` 59 of
      0 -> 0.0
      1 -> -0.0
      2 -> 1 / 0
      3 -> -1 / 0
      4 -> castWord64ToDouble (0x7ff8000000000000 `xor` (s .&. 0xfffff))
      5 -> castWord64ToDouble (0x0000000000000001 + (s .&. 0xfff)) -- subnormal
      6 -> castWord64ToDouble (s .&. 0x800fffffffffffff) -- signed subnormal
      7 -> fromIntegral (s .&. 0xffff) - 32768 -- small integers: exact sums
      8 -> 1.0e300 * (fromIntegral (s .&. 0xff) - 128)
      _ -> castWord64ToDouble (s .&. 0xbfefffffffffffff) -- finite, magnitude below 2

-- | Equal bits, or both NaN.
sameFloat :: Double -> Double -> Bool
sameFloat a b = castDoubleToWord64 a == castDoubleToWord64 b || (isNaN a && isNaN b)

floatArray :: [Double] -> IO P.MPrimArr
floatArray xs = do
  a <- P.new P.Floats (length xs)
  forM_ (zip [0 ..] xs) \(i, x) -> P.writeWord a i (castDoubleToWord64 x)
  pure a

readFloats :: P.MPrimArr -> Int -> Int -> IO [Double]
readFloats a off n = mapM (fmap castWord64ToDouble . P.readWord a) [off .. off + n - 1]

-- Lengths: every one up to 3000 crosses every step of reduce's step-down
-- and every block boundary of scan; offsets 0 to 7.
kernelTests :: Test ()
kernelTests =
  tests
    [ scope "reduce z Float.+ at every length to 3000 and each offset" $ do
        let xs = take 3010 (floats 11)
        arr <- io (floatArray xs)
        forM_ [0 .. 3000] \n -> do
          let off = n `mod` 8
              want = reduceModel (-0.0) (+) (take n (drop off xs))
          got <- io (K.reduceAddF64 arr off n (-0.0))
          unless (sameFloat want got) $
            crash ("reduce, length " <> show n <> ": " <> show got <> ", wanted " <> show want)
        ok,
      scope "reduce z Float.+ with exact sums, so a wrong order shows only in the bits of zeros" $ do
        let xs = map (\w -> fromIntegral (w .&. 0xff) - 128) (take 1000 (lcg 13)) :: [Double]
        arr <- io (floatArray xs)
        got <- io (K.reduceAddF64 arr 0 1000 5.5)
        expect (sameFloat (reduceModel 5.5 (+) xs) got),
      scope "reduce of nothing is z" $ do
        arr <- io (floatArray [])
        got <- io (K.reduceAddF64 arr 0 0 (-0.0))
        expectEqual (castDoubleToWord64 (-0.0)) (castDoubleToWord64 got),
      scope "scan z Float.+ at every length to 1100 and each offset, and in place" $ do
        let xs = take 1110 (floats 17)
        src <- io (floatArray xs)
        forM_ [0 .. 1100] \n -> do
          let off = n `mod` 8
              want = scanModel 0.25 (+) (take n (drop off xs))
          dst <- io (P.new P.Floats (n + 3))
          io (K.scanAddF64 dst 3 src off n 0.25)
          got <- io (readFloats dst 3 n)
          unless (and (zipWith sameFloat want got)) $
            crash ("scan, length " <> show n)
          -- exactly in place
          inplace <- io (floatArray (take n (drop off xs)))
          io (K.scanAddF64 inplace 0 inplace 0 n 0.25)
          got' <- io (readFloats inplace 0 n)
          unless (and (zipWith sameFloat want got')) $
            crash ("scan in place, length " <> show n)
        ok,
      scope "the kernels' bits on a fixed input" $ do
        -- One input, the same on every target: the sum and the last prefix
        -- sum of 3000 hard floats. Every CI target must give these bits.
        let xs = take 3000 (filter (not . isNaN) (floats 23))
        arr <- io (floatArray xs)
        s <- io (K.reduceAddF64 arr 0 3000 (-0.0))
        dst <- io (P.new P.Floats 3000)
        io (K.scanAddF64 dst 0 arr 0 3000 (-0.0))
        lastScan <- io (castWord64ToDouble <$> P.readWord dst 2999)
        expectEqual
          (castDoubleToWord64 (reduceModel (-0.0) (+) xs), castDoubleToWord64 (last (scanModel (-0.0) (+) xs)))
          (castDoubleToWord64 s, castDoubleToWord64 lastScan)
    ]

-- * The radix sort against the reference

-- | An array of a kind holding these words.
wordArray :: P.Kind -> [Word64] -> IO P.MPrimArr
wordArray k ws = do
  a <- P.new k (length ws)
  forM_ (zip [0 ..] ws) \(i, w) -> P.writeWord a i w
  pure a

-- | Words for a kind, with many duplicates (so stability shows) and, for
-- Floats, the hard values.
sortInput :: P.Kind -> Word64 -> Int -> [Word64]
sortInput k seed n = case k of
  P.Floats -> map castDoubleToWord64 (take n (floats seed))
  _ -> take n (zipWith pick (lcg seed) (lcg (seed + 7)))
  where
    pick r s
      | r `shiftR` 62 == 0 = s .&. 15 -- small: many equal
      | r `shiftR` 62 == 1 = maxBound - (s .&. 3)
      | otherwise = s

sortTests :: Test ()
sortTests =
  scope "every operation, kind, length and offset, against the reference" $ do
    forM_ [P.Floats, P.Ints, P.Nats] \k ->
      forM_ [0, 1, 2, 3, 7, 8, 9, 100, 257, 1000, 4099] \n -> do
        let off = n `mod` 5
            ws = sortInput k (fromIntegral n + 3) (n + off)
            run f op args = io (Ops.runCheck (f "sort" op args))
            both op mk = do
              -- the same arguments, each with fresh arrays, through each implementation
              (args1, out1) <- io mk
              (args2, out2) <- io mk
              r1 <- run Ops.sortOp op args1
              r2 <- run Ops.sortOpReference op args2
              o1 <- io (mapM (P.readWord out1) [0 .. n - 1])
              o2 <- io (mapM (P.readWord out2) [0 .. n - 1])
              let res = either (const Nothing) Just
              unless (res r1 == res r2 && o1 == o2) $
                crash (show (k, n, op))
            w = fromIntegral
            sortArgs = do
              src <- wordArray k ws
              dst <- P.new P.Nats n
              dstK <- P.new k n
              pure (src, dst, dstK)
        forM_ [Ops.Sort, Ops.SortDescending] \op ->
          both op do
            (src, _, dstK) <- sortArgs
            pure ([Left dstK, Right 0, Left src, Right (w off), Right (w n)], dstK)
        forM_ [Ops.SortIndices, Ops.SortDescendingIndices] \op ->
          both op do
            (src, dst, _) <- sortArgs
            pure ([Left dst, Right 0, Left src, Right (w off), Right (w n)], dst)
        forM_ [Ops.SmallestIndices, Ops.LargestIndices] \op ->
          both op do
            (src, dst, _) <- sortArgs
            pure ([Right (w (n `div` 3)), Left dst, Right 0, Left src, Right (w off), Right (w n)], dst)
        unless (n == 0) $ forM_ [Ops.MinIndex, Ops.MaxIndex] \op ->
          both op do
            (src, dst, _) <- sortArgs
            pure ([Left src, Right (w off), Right (w n)], dst)
        -- search: queries against the sorted input
        both Ops.SearchIndices do
          (src, dst, dstK) <- sortArgs
          _ <- Ops.runCheck (Ops.sortOp "sort" Ops.Sort [Left dstK, Right 0, Left src, Right (w off), Right (w n)])
          qs <- wordArray k (sortInput k 99 n)
          pure ([Left dst, Right 0, Left dstK, Right 0, Right (w n), Left qs, Right 0, Right (w n)], dst)
    ok
