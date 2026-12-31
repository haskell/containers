{-# LANGUAGE CPP #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ViewPatterns #-}

{- OPTIONS_GHC -ddump-simpl -dsuppress-coercions -dsuppress-coercion-types #-}

module Data.Sequence.Internal.Sorting.Arrayer where -- (Arrayer, newArrayer, insert, unsafeToChunks) where

import Utils.Containers.Internal.SmallArray
import Utils.Containers.Internal.PrimArray
import Utils.Containers.Internal.UnliftedMutVar
import Data.STRef
import Control.Monad.ST (ST)
import Data.Sequence.Internal (FingerTree (..), snocTree)
import Control.Monad (when)
import Data.Sequence.Internal.Sorting.Partitioner (Chunk (..))


-- A machine for dumping all the elements of a sequence into arrays. We can use this when
-- finding the medians of groups of five in the initial sequence so that we don't have to
-- walk that big tree again.
data Arrayer s a = Arrayer {
    _size :: !Int  -- The size of each array of elements
  , _cursor :: !(MutablePrimArray s Int) -- The position within the array we're currently constructing
  , _in_progress :: !(UnliftedMutVar s (SmallMutableArray s a)) -- The array we're currently writing to
  , _complete :: !(STRef s (FingerTree (SmallArray a))) -- The finished arrays
  }

newArrayer :: Int -> ST s (Arrayer s a)
newArrayer !sz = do
  cursor <- newPrimArray 1
  writePrimArray cursor 0 0
  msa <- newSmallArray sz (error "uninitialized array element")
  in_progress <- newUnliftedMutVar msa
  complete <- newSTRef EmptyT
  pure (Arrayer sz cursor in_progress complete)
-- I can't imagine why we'd ever want to inline this.
{-# NOINLINE newArrayer #-}

-- insert ends up rather larger than I'd like. GHC seems to be doing some
-- unnecessary case splitting or something, leading to cleanup being called from
-- three different places. I tried marking both sz and ix NOINLINE, but that
-- didn't help any. We'll have to dig deeper into the Core if it proves problematic.
insert :: a -> Arrayer s a -> ST s ()
insert item pt@Arrayer{_cursor = cursorRef, _in_progress = in_progress, _size = sz } = do
  cursor <- fromIntegral <$> readPrimArray cursorRef 0
  sma <- readUnliftedMutVar in_progress
  writeSmallArray sma cursor item
  writePrimArray cursorRef 0 (fromIntegral (cursor + 1))
  when (cursor == sz - 1) $ cleanup sz sma pt
{-# INLINE insert #-}

-- When we fill up the array, we need to stick it in the complete list, and
-- replace it with a new one. There's a fair bit of mucking about, so we pull the code out of
-- `insert` to let that stay small.
cleanup :: Int -> SmallMutableArray s a
               -> Arrayer s a
               -> ST s ()
cleanup sz sma Arrayer{_complete = complete, _in_progress = in_progress, _cursor = cursorRef} =
  do
    complete_list <- readSTRef complete
    sa <- unsafeFreezeSmallArray sma
    writeSTRef complete $! snocTree complete_list sa
    
    new_sma <- newSmallArray sz (error "uninitialized")
    writeUnliftedMutVar in_progress new_sma
    writePrimArray cursorRef 0 0
{-# NOINLINE cleanup #-}

-- This is "unsafe" in the same way as unsafeFreezeArray. Nothing may be
-- inserted into the arrayer after unsafeToChunks has been called on it.
unsafeToChunks :: Arrayer s a -> ST s (FingerTree (Chunk a))
unsafeToChunks (Arrayer _ cursorRef in_progress complete) = do
  cursor <- fromIntegral <$> readPrimArray cursorRef 0
  mar <- readUnliftedMutVar in_progress
  shrinkSmallMutableArray mar cursor
  ar <- unsafeFreezeSmallArray mar
  complete_list <- readSTRef complete
  let complete_list'
        | null ar = complete_list
        | otherwise = complete_list `snocTree` ar
  pure $ ChunkUnsorted . Single <$> complete_list'
-- I don't imagine there's a good reason to inline this either.
{-# NOINLINE unsafeToChunks #-}
