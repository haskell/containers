{-# LANGUAGE CPP #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TypeFamilies #-}

module Utils.Containers.Internal.UnliftedClass
  (PrimUnlifted (..), UnliftedType) where
import Utils.Containers.Internal.SmallArray (SmallArray (..), SmallMutableArray (..))
import GHC.Exts (SmallArray#, SmallMutableArray#)
#if !MIN_VERSION_base(4,16,0)
import GHC.Exts (TYPE, RuntimeRep(UnliftedRep))
#else
import GHC.Exts (UnliftedType)
#endif

class PrimUnlifted a where
  type Unlifted a :: UnliftedType
  toUnlifted# :: a -> Unlifted a
  fromUnlifted# :: Unlifted a -> a

instance PrimUnlifted (SmallArray a) where
  type Unlifted (SmallArray a) = SmallArray# a
  toUnlifted# (SmallArray a) = a
  fromUnlifted# a = SmallArray a

instance PrimUnlifted (SmallMutableArray s a) where
  type Unlifted (SmallMutableArray s a) = SmallMutableArray# s a
  toUnlifted# (SmallMutableArray a) = a
  fromUnlifted# a = SmallMutableArray a

#if !MIN_VERSION_base(4,16,0)
type UnliftedType = TYPE 'UnliftedRep
#endif
