{-# LANGUAGE CPP, MagicHash #-}

-- |
-- Module      : Data.Primitive.MachDeps
-- Copyright   : (c) Roman Leshchinskiy 2009-2012
-- License     : BSD-style
--
-- Maintainer  : Roman Leshchinskiy <rl@cse.unsw.edu.au>
-- Portability : non-portable
--
-- Machine-dependent constants.

module Utils.Containers.Internal.MachDeps where

#include "MachDeps.h"

sIZEOF_INT,
 sIZEOF_WORD,
 sIZEOF_INT8,
 sIZEOF_WORD8,
 sIZEOF_INT16,
 sIZEOF_WORD16,
 sIZEOF_INT32,
 sIZEOF_WORD32,
 sIZEOF_INT64,
 sIZEOF_WORD64 :: Int

sIZEOF_INT = SIZEOF_HSINT
sIZEOF_WORD = SIZEOF_HSWORD
sIZEOF_INT8 = SIZEOF_INT8
sIZEOF_WORD8 = SIZEOF_WORD8
sIZEOF_INT16 = SIZEOF_INT16
sIZEOF_WORD16 = SIZEOF_WORD16
sIZEOF_INT32 = SIZEOF_INT32
sIZEOF_WORD32 = SIZEOF_WORD32
sIZEOF_INT64 = SIZEOF_INT64
sIZEOF_WORD64 = SIZEOF_WORD64
