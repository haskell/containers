{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE BangPatterns #-}

{- OPTIONS_GHC -ddump-simpl #-}

module Data.Sequence.Internal.Sorting.Med5
  ( Med5
  , newMed5
  , insert
  , unsafeFreezeMed5
  ) where

import Utils.Containers.Internal.SmallArray
import Utils.Containers.Internal.PrimArray
import Control.Monad.ST (ST)
import Data.Foldable (toList)
import Control.Monad (when)
import Data.Word (Word32)
import Utils.Containers.Internal.UnliftedMutVar
import Data.STRef
import GHC.Exts (lazy)
import Data.Sequence.Internal (FingerTree (..), snocTree)
import qualified Data.List as L

data Med5 s a = Med5 {
    _array_size :: !Int  -- The size of each array of elements to produce
  , _cursors :: !(MutablePrimArray s Word32) -- The position within the array we're currently constructing
                                             -- and the position within the buffer
  , _in_progress :: !(UnliftedMutVar s (SmallMutableArray s a)) -- The array we're currently writing to
  , _complete :: !(STRef s (FingerTree (SmallArray a))) -- The finished arrays
  , _buffer :: !(SmallMutableArray s a)
  }

insert :: forall s a. (a -> a -> Ordering) -> a -> Med5 s a -> ST s ()
insert cmp item !m5 = do
  buff_cur <- readPrimArray (_cursors m5) 1
  if buff_cur == 4
    then
      do
        in_progress <- readUnliftedMutVar (_in_progress m5)
        let buffer = _buffer m5
        a0 <- readSmallArray buffer 0
        a1 <- readSmallArray buffer 1
        a2 <- readSmallArray buffer 2
        a3 <- readSmallArray buffer 3
        med <- median5 cmp a0 a1 a2 a3 item
        out_cur <- readPrimArray (_cursors m5) 0
        writeSmallArray in_progress (fromIntegral out_cur) med
        writePrimArray (_cursors m5) 1 0  -- Reset the buffer cursor
        writePrimArray (_cursors m5) 0 (out_cur + 1)
        when (fromIntegral (out_cur + 1) == _array_size m5) $ do
          ar <- unsafeFreezeSmallArray in_progress
          complete <- readSTRef (_complete m5)
          writeSTRef (_complete m5) (complete `snocTree` ar)
          writePrimArray (_cursors m5) 0 0
          mar <- newSmallArray (_array_size m5) undefined
          writeUnliftedMutVar (_in_progress m5) mar
    else do
      writePrimArray (_cursors m5) 1 (buff_cur + 1)
      writeSmallArray (_buffer m5) (fromIntegral buff_cur) item

unsafeFreezeMed5 :: (a -> a -> Ordering) -> Med5 s a -> ST s (FingerTree (SmallArray a))
unsafeFreezeMed5 cmp m5@Med5{_buffer = buffer} = do
  in_progress <- readUnliftedMutVar (_in_progress m5)
  out_cur <- readPrimArray (_cursors m5) 0
  buff_cur <- readPrimArray (_cursors m5) 1
  complete <- readSTRef (_complete m5)
  fbuffer <- unsafeFreezeSmallArray buffer
  out_len <-
    if buff_cur /= 0
      then do
        let !med_remains = L.sortBy cmp (take (fromIntegral buff_cur) (toList fbuffer)) !! (fromIntegral buff_cur `quot` 2)
        writeSmallArray in_progress (fromIntegral out_cur) med_remains
        pure (out_cur + 1)
    else
      pure out_cur
  shrinkSmallMutableArray in_progress (fromIntegral out_len)
  ip <- unsafeFreezeSmallArray in_progress
  pure (complete `snocTree` ip)

newMed5 :: Word32 -> ST s (Med5 s a)
newMed5 !sz = do
  cursors <- newPrimArray 2
  writePrimArray cursors 0 0
  writePrimArray cursors 1 0
  in_progress <- do
    ar <- newSmallArray (fromIntegral sz) undefined
    newUnliftedMutVar ar
  complete <- newSTRef EmptyT
  buffer <- newSmallArray 4 undefined
  pure (Med5 (fromIntegral sz) cursors in_progress complete buffer)
-- I can't imagine why we'd ever want to inline this.
{-# NOINLINE newMed5 #-}


{-
For testing
fives :: Ord a => [a] -> [SmallArray a]
fives as = runST $ do
  m5 <- newMed5 7
  mapM_ (\a -> insert compare a m5) as
  unsafeFreezeMed5 compare m5
-}

-- | Calculate the median of five elements using six comparisons.
median5 :: Applicative f => (a -> a -> Ordering) -> a -> a -> a -> a -> a -> f a
median5 cmp a b c d e =
  if a'' `le` c''
    then mini b'' c''
    else mini a'' d''
  where
    !(a', b') = order a b
    !(c', d') = order c d
    !(a'', b'', c'', d'')
      | a' `le` c'  -- discard a'
      , (x, y) <- order b' e
      = (x, y, c', d')
      | (x, y) <- order d' e   -- discard c'
      = (a', b', x, y)

    mini x y
      | x `le` y = pure (lazy x)
      | otherwise = pure (lazy y)

    order x y
      | x `le` y = (x, y)
      | otherwise = (y, x)

    -- Why the crazy calls to `lazy`? Without those, we end up reboxing the result
    -- when specializing to a boxed type like Int.  TODO Evaluate whether this is
    -- worth doing or whether we're better off eating that extra allocation.
    x `le` y = cmp (lazy x) (lazy y) /= GT
{-# INLINE median5 #-}


{- For boxing experiments
blang :: Int -> Int -> Int -> Int -> Int -> Int
blang a b c d e = getSolo $ median5 compare a b c d e
-}
