{-# LANGUAGE BangPatterns #-}

module Data.Sequence.Internal.Sorting.MergeSort where

import Utils.Containers.Internal.SmallArray
import Utils.Containers.Internal.Strict
import Control.Monad.ST (ST, runST)
import Control.Monad (unless)

-- The size of chunks to insertion sort
chunkSize :: Int
chunkSize = 11

-- | Sort chunks of chunkSize elements using an insersion sort.
firstPass :: (a -> a -> Ordering) -> SmallArray a -> ST s (SmallMutableArray s a)
firstPass cmp sa = do
  sma <- newSmallArray sz (error "firstpass thunk")
  let
    go i
      | let i' = i + chunkSize
      , i' < sz
      = insertionSortByBounds cmp sa i i' sma >> go i'
      | otherwise
      = insertionSortByBounds cmp sa i sz sma
  go 0
  pure sma
  where
    !sz = sizeofSmallArray sa
{-# INLINE firstPass #-}

mergeAll :: (a -> a -> Ordering) -> Int -> SmallMutableArray s a -> SmallMutableArray s a -> ST s (SmallMutableArray s a, SmallMutableArray s a)
mergeAll cmp sz ar aux = go chunkSize ar aux
  where
    go ps src dst
      | ps <= sz
      = mergeUp cmp sz ps src dst >> go (2 * ps) dst src
      | otherwise
      = pure (src, dst)
{-# INLINE mergeAll #-}

mergeSort :: (a -> a -> Ordering) -> SmallArray a -> SmallArray a
mergeSort cmp sa = runST $ do
  sma <- firstPass cmp sa
  aux <- newSmallArray sz (error "mergeSort thunk")
  (res, _) <- mergeAll cmp sz sma aux
  unsafeFreezeSmallArray res
  where
    sz = sizeofSmallArray sa
{-# INLINE mergeSort #-}

sortSplitArray :: (a -> a -> Ordering) -> Int -> SmallArray a -> StrictPair (SmallArray a) (SmallArray a)
sortSplitArray cmp ix sa = runST $ do
  sma <- firstPass cmp sa
  aux <- newSmallArray sz (error "sortSplitArray thunk")
  (res, spare) <- mergeAll cmp sz sma aux
  copySmallMutableArray spare 0 res ix (sz - ix)
  shrinkSmallMutableArray spare (sz - ix)
  shrinkSmallMutableArray res ix
  (:*:) <$> unsafeFreezeSmallArray res <*> unsafeFreezeSmallArray spare
  where
    sz = sizeofSmallArray sa

mergeUp :: (a -> a -> Ordering) -> Int -> Int -> SmallMutableArray s a -> SmallMutableArray s a -> ST s ()
mergeUp cmp sz ps src dst = go 0
  where
    go s1
      | end <= sz
      = do
          merge cmp s1 s2 end src dst
          go end
      | s2 < sz
      = merge cmp s1 s2 sz src dst
      | otherwise
      = copy s1
      where
        copy i
          | i == sz = pure ()
          | otherwise = do
              v <- readSmallArray src i
              writeSmallArray dst i v
              copy (i + 1)
        s2 = s1 + ps
        end = s2 + ps
{-# INLINE mergeUp #-}

-- | Sorts the portion of the array delimited by [l,u). This is adapted from
-- vector-algorithms, but skips the special code for sorting up to four elements.
insertionSortByBounds :: (a -> a -> Ordering) -> SmallArray a -> Int -> Int -> SmallMutableArray s a -> ST s ()
insertionSortByBounds cmp a l u dst = sort 0
 where
   sort i = unless (i == u) $
       do let !v = indexSmallArray a i
          insert cmp dst l v i
          sort (i+1)
{-# INLINE insertionSortByBounds #-}

-- Given a sorted array in [l,u), inserts val into its proper position,
-- yielding a sorted [l,u]
insert :: (a -> a -> Ordering) -> SmallMutableArray s a -> Int -> a -> Int -> ST s ()
insert cmp a l = loop
 where
 loop val j
   | j <= l    = writeSmallArray a l val
   | otherwise = do e <- readSmallArray a (j - 1)
                    case cmp val e of
                      LT -> writeSmallArray a j e >> loop val (j - 1)
                      _  -> writeSmallArray a j val
{-# INLINE insert #-}

merge :: (a -> a -> Ordering) -> Int -> Int -> Int -> SmallMutableArray s a -> SmallMutableArray s a -> ST s ()
merge cmp start1 start2 end src dst = do
      v1 <- readSmallArray src start1
      v2 <- readSmallArray src start2
      go start1 v1 start2 v2 start1
  where
    go i1 v1 i2 v2 ix
      | cmp v1 v2 /= GT
      = do
          writeSmallArray dst ix v1
          wrotev1 (i1 + 1) i2 v2 (ix + 1)
     | otherwise
     = do
          writeSmallArray dst ix v2
          wrotev2 i1 v1 (i2 + 1) (ix + 1)
    wrotev1 i1 i2 v2 ix
      | i1 == start2
      = copy i2 v2 end ix
      | otherwise
      = do
          v1 <- readSmallArray src i1
          go i1 v1 i2 v2 ix

    wrotev2 i1 v1 i2 ix
      | i2 == end
      = copy i1 v1 start2 ix
      | otherwise
      = do
          v2 <- readSmallArray src i2
          go i1 v1 i2 v2 ix

    copy i v stop ix = do
      unless (i == stop) $ do
        writeSmallArray dst ix v
        v' <- readSmallArray src (i + 1)
        copy (i + 1) v' stop (ix + 1)

{-
test :: Ord a => Int -> Int -> Int -> a -> SmallArray a -> SmallArray a
test start1 start2 end initial sa = runST $ do
  src <- thawSmallArray sa 0 (length sa)
  dst <- newSmallArray (length sa) initial
  merge compare start1 start2 end src dst
  unsafeFreezeSmallArray dst
-}
