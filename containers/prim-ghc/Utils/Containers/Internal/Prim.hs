{-# LANGUAGE CPP #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE ScopedTypeVariables #-}


module Utils.Containers.Internal.Prim where
import Data.Proxy (Proxy)

import GHC.Word (Word8(..), Word16(..), Word32(..), Word64(..))
import GHC.Int (Int8(..), Int16(..), Int32(..), Int64(..))
import GHC.Exts
import Utils.Containers.Internal.MachDeps

-- | A greatly stripped-down version of the @Prim@ class in @primitive@.
-- We only need a few methods.
class Prim a where

  -- | The size of values of type @a@ in bytes.
  --
  -- @since 0.9.0.0
  sizeOfType# :: Proxy a -> Int#

  -- | Read a value from the mutable array. The offset is in elements of type
  -- @a@ rather than in bytes.
  readByteArray# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, a #)

  -- | Write a value to the mutable array. The offset is in elements of type
  -- @a@ rather than in bytes.
  writeByteArray# :: MutableByteArray# s -> Int# -> a -> State# s -> State# s

#define derivePrim(ty, ctr, sz, rd_arr, wr_arr) \
instance Prim (ty) where {                                        \
  sizeOfType# _ = unI# sz                                         \
; readByteArray#  arr# i# s# = case rd_arr arr# i# s# of          \
                        { (# s1#, x# #) -> (# s1#, ctr x# #) }    \
; writeByteArray# arr# i# (ctr x#) s# = wr_arr arr# i# x# s#      \
; {-# INLINE sizeOfType# #-}                                      \
; {-# INLINE readByteArray# #-}                                   \
; {-# INLINE writeByteArray# #-}                                  \
}

unI# :: Int -> Int#
unI# (I# n#) = n#

-- We only derive instances for the types we're reasonably likely to need.
-- We can easily add more if necessary.
derivePrim(Word, W#, sIZEOF_WORD, readWordArray#, writeWordArray#)
derivePrim(Word8, W8#, sIZEOF_WORD8, readWord8Array#, writeWord8Array#)
derivePrim(Word16, W16#, sIZEOF_WORD16, readWord16Array#, writeWord16Array#)
derivePrim(Word32, W32#, sIZEOF_WORD32, readWord32Array#, writeWord32Array#)
derivePrim(Word64, W64#, sIZEOF_WORD64, readWord64Array#, writeWord64Array#)
derivePrim(Int, I#, sIZEOF_INT, readIntArray#, writeIntArray#)
derivePrim(Int8, I8#, sIZEOF_INT8, readInt8Array#, writeInt8Array#)
derivePrim(Int16, I16#, sIZEOF_INT16, readInt16Array#, writeInt16Array#)
derivePrim(Int32, I32#, sIZEOF_INT32, readInt32Array#, writeInt32Array#)
derivePrim(Int64, I64#, sIZEOF_INT64, readInt64Array#, writeInt64Array#)
