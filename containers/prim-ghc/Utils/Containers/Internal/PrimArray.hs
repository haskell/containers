{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE RoleAnnotations #-}

module Utils.Containers.Internal.PrimArray where
import GHC.Exts
import GHC.ST (ST (..))
import Utils.Containers.Internal.Prim
import Data.Proxy (Proxy (..))

data MutablePrimArray s a = MutablePrimArray (MutableByteArray# s)
type role MutablePrimArray nominal nominal

-- | Create a new mutable primitive array of the given length. The
-- underlying memory is left uninitialized.
--
-- /Note:/ this function does not check if the input is non-negative.
newPrimArray :: forall a s. Prim a => Int -> ST s (MutablePrimArray s a)
{-# INLINE newPrimArray #-}
newPrimArray (I# n#)
  = ST (\s# ->
      case newByteArray# (n# *# sizeOfType# (Proxy :: Proxy a)) s# of
        (# s'#, arr# #) -> (# s'#, MutablePrimArray arr# #)
    )

-- | Read a value from the array at the given index.
--
-- /Note:/ this function does not do bounds checking.
readPrimArray :: Prim a => MutablePrimArray s a -> Int -> ST s a
{-# INLINE readPrimArray #-}
readPrimArray (MutablePrimArray arr#) (I# i#)
  = ST (readByteArray# arr# i#)

-- | Write an element to the given index.
--
-- /Note:/ this function does not do bounds checking.
writePrimArray
  :: Prim a
  => MutablePrimArray s a -- ^ array
  -> Int -- ^ index
  -> a -- ^ element
  -> ST s ()
{-# INLINE writePrimArray #-}
writePrimArray (MutablePrimArray arr#) (I# i#) x
  = ST (\s# -> (# writeByteArray# arr# i# x s#, () #))
