{-# LANGUAGE CPP #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ViewPatterns #-}

{- OPTIONS_GHC -ddump-simpl -dsuppress-coercions -dsuppress-coercion-types #-}

module Data.Sequence.Internal.Sorting.Partitioner (Chunk (..), Partitioner, newPartitioner, insert, unsafeToChunks) where

import Utils.Containers.Internal.SmallArray
import Utils.Containers.Internal.PrimArray
import Utils.Containers.Internal.UnliftedSmallArray
import Control.Monad.ST (ST)
import Data.Foldable (for_)
import Data.Word (Word16)
import Data.Sequence.Internal (FingerTree (..), Sized (..), snocTree, appendTree)
import Control.Monad (when)
import Data.Functor.Compose

data Chunk a
  = ChunkSorted !(SmallArray a)
  | ChunkUnsorted !(FingerTree (SmallArray a))  -- This list represents a *single* bucket
  -- TODO: using a finger tree here is overkill. We could even use a list with its size.
  -- But a finger tree is very simple to deal with, so we're doing that for now.

instance Sized (Chunk a) where
  size (ChunkSorted ar) = sizeofSmallArray ar
  size (ChunkUnsorted ars) = size ars

instance Foldable Chunk where
  foldr c n (ChunkSorted ar) = foldr c n ar
  foldr c n (ChunkUnsorted ar) = foldr c n (Compose ar)
  length (ChunkSorted ar) = length ar
  length (ChunkUnsorted ars) = size ars

-- A binary search tree with static keys representing the pivots.
data Partitioner s a = Partitioner {
    _unequal_size :: !Int  -- The size of each array of elements not equal to the pivot
  , _equal_size   :: !Int  -- The size of each array of elements equal to the pivot
     -- TODO Check whether we'd be better off using Word32 here
  , _cursors :: !(MutablePrimArray s Word16) -- The position within each array we're currently constructing
  , _in_progress :: !(SmallMutableUnliftedArray s (SmallMutableArray s a)) -- The arrays we're currently writing to
  , _complete :: !(SmallMutableArray s (FingerTree (SmallArray a))) -- The finished arrays
  , _pivot :: !a
  }

newPartitioner :: Int -> Int -> a -> ST s (Partitioner s a)
newPartitioner !szb !sze _pivot
  | szb > fromIntegral (maxBound :: Word16) ||
      sze > fromIntegral (maxBound :: Word16)
  = error "Chunk sizes must fit in Word16"
newPartitioner !szb !sze pivot = do
  cursors <- newPrimArray 3
  writePrimArray cursors 0 0
  writePrimArray cursors 1 0
  writePrimArray cursors 2 0
  in_progress <- unsafeNewSmallUnliftedArray 3
  complete <- newSmallArray 3 EmptyT
  for_ [0..2] (\i -> do
    writePrimArray cursors i 0
    sa <- newSmallArray (if i == 1 then sze else szb) (error "uninitialized array element")
    writeSmallUnliftedArray in_progress i sa)
  pure (Partitioner szb sze cursors in_progress complete pivot)
-- I can't imagine why we'd ever want to inline this.
{-# NOINLINE newPartitioner #-}

-- insert ends up rather larger than I'd like. GHC seems to be doing some
-- unnecessary case splitting or something, leading to cleanup being called from
-- three different places. I tried marking both sz and ix NOINLINE, but that
-- didn't help any. We'll have to dig deeper into the Core if it proves problematic.
insert :: (a -> a -> Ordering) -> a -> Partitioner s a -> ST s ()
insert cmp item pt@Partitioner{_cursors = cursors, _in_progress = in_progress } = do
  cursor <- fromIntegral <$> readPrimArray cursors ix
  sma <- readSmallUnliftedArray in_progress ix
  let sz | ix == 1 = _equal_size pt
         | otherwise = _unequal_size pt
  writeSmallArray sma cursor item
  writePrimArray cursors ix (fromIntegral (cursor + 1))
  when (cursor == sz - 1) $ cleanup ix sz sma pt
  where
    ix = fromEnum $ cmp item (_pivot pt)
{-# INLINE insert #-}

-- When we fill up the array, we need to stick it in the complete list, and
-- replace it with a new one. There's a fair bit of mucking about, so we pull the code out of
-- `insert` to let that stay small.
cleanup :: Int -> Int -> SmallMutableArray s a
                      -> Partitioner s a
                      -> ST s ()
cleanup ix sz sma Partitioner{_complete = complete, _in_progress = in_progress, _cursors = cursors} =
  do
    complete_list <- readSmallArray complete ix
    sa <- unsafeFreezeSmallArray sma
    writeSmallArray complete ix $! snocTree complete_list sa
    
    new_sma <- newSmallArray sz (error "uninitialized")
    writeSmallUnliftedArray in_progress ix new_sma
    writePrimArray cursors ix 0
{-# NOINLINE cleanup #-}

-- This is "unsafe" in the same way as unsafeFreezeArray. Nothing may be
-- inserted into the partitioner after unsafeToChunks has been called on it.
unsafeToChunks :: Partitioner s a -> ST s (FingerTree (Chunk a))
unsafeToChunks (Partitioner _ _ cursors in_progress complete _) = do
  for_ [0 .. 2] $ \i -> do
    cursor <- fromIntegral <$> readPrimArray cursors i
    mar <- readSmallUnliftedArray in_progress i
    shrinkSmallMutableArray mar cursor
    ar <- unsafeFreezeSmallArray mar
    when (not (null ar)) $ do
      complete_list <- readSmallArray complete i
      writeSmallArray complete i (complete_list `snocTree` ar)
  frozen_complete <- unsafeFreezeSmallArray complete
  pure (dfs frozen_complete)
-- I don't imagine there's a good reason to inline this either.
{-# NOINLINE unsafeToChunks #-}

dfs :: SmallArray (FingerTree (SmallArray a)) -> FingerTree (Chunk a)
dfs lists = check (indexSmallArray lists 0) `appendTree`
            fmap ChunkSorted (indexSmallArray lists 1) `appendTree`
            check (indexSmallArray lists 2)
  where
    check ar
      | null ar = EmptyT
      | otherwise = Single . ChunkUnsorted $ ar

{-
testy :: Ord a => Int -> Int -> a -> [a] -> FingerTree (Chunk a)
testy szb sze pivot els = runST $ do
  pt <- newPartitioner szb sze pivot
  mapM_ (\el -> insert compare el pt) els
  unsafeToChunks pt
  -}
