{-# LANGUAGE BangPatterns #-}
{-# language EmptyCase #-}
module Data.Sequence.Internal.Sorting.Median where
import Data.Sequence.Internal.Sorting.Med5 (newMed5)
import qualified Data.Sequence.Internal.Sorting.Med5 as Med5
import Data.Sequence.Internal.Sorting.Partitioner (newPartitioner, Chunk (..))
import qualified Data.Sequence.Internal.Sorting.Partitioner as Partitioner
import Control.Monad.ST
import Data.Foldable
import qualified Data.List as L
import Utils.Containers.Internal.SmallArray
import Data.Sequence.Internal (size, lookupTree, Place (..))
import Data.Functor.Compose

-- Calculate the median of the given container, which is assumed to contain the given number of elements
median :: Foldable f => (a -> a -> Ordering) -> Int -> f a -> a
median cmp sz t = select cmp (sz `quot` 2) sz t

select :: Foldable f => (a -> a -> Ordering) -> Int -> Int -> f a -> a
select cmp i sz t
  | sz <= 11
  -- TODO use an array sort here, probably, and tune the threshold
  = L.sortBy cmp (toList t) !! i
select cmp i sz t = runST $ do
  -- TODO tuning
  med5 <- newMed5 (fromIntegral $ max 2 (min ((sz + 4) `quot` 5) 2048))
  for_ t $ \a -> Med5.insert cmp a med5
  whatsit <- Med5.unsafeFreezeMed5 cmp med5
  let !pivot = median cmp (size whatsit) (Compose whatsit)
  partitioner <- newPartitioner (fromIntegral $ max 2 (min ((sz + 4) `quot` 5) 2048))
                                (fromIntegral $ max 2 (min ((sz + 4) `quot` 8) 2048))
                                pivot
  for_ t $ \a -> Partitioner.insert cmp a partitioner
  blah <- Partitioner.unsafeToChunks partitioner
  case lookupTree i blah of { Place i' q -> 
  case q of
    ChunkSorted srt -> indexSmallArrayM srt 0
    ChunkUnsorted unsrt -> pure $ select cmp i' (size unsrt) (Compose unsrt) }

{-

-- | Calculate the nth element of the given container, using the given element as the initial
-- pivot.
selectWithPivot :: Foldable f => (a -> a -> Ordering) -> Int -> a -> Int -> f a -> a
selectWithPivot cmp i _pivot sz t 
  | sz <= 11
  -- TODO use an array sort here, and tune the threshold
  = L.sortBy cmp (toList t) !! i
selectWithPivot cmp i pivot sz t = runST $ do
  partitioner <- newPartitioner (fromIntegral $ max 2 (min ((sz + 4) `quot` 5) 2048))
                                (fromIntegral $ max 2 (min ((sz + 4) `quot` 8) 2048))
                                pivot
  for_ t $ \a -> Partitioner.insert cmp a partitioner
  blah <- 

-}
