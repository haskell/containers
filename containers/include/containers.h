/*
 * Common macros for containers
 */

#ifndef HASKELL_CONTAINERS_H
#define HASKELL_CONTAINERS_H

/*
 * On GHC and MicroHs, include MachDeps.h to get WORD_SIZE_IN_BITS macro.
 */
#if defined(__GLASGOW_HASKELL__) || defined(__MHS__)
#include "MachDeps.h"
#endif

#if defined(__GLASGOW_HASKELL__) || defined(__MHS__)
#define DEFINE_PATTERN_SYNONYMS 1
#endif

#ifdef __GLASGOW_HASKELL__
# define USE_ST_MONAD 1
# if defined(WORDS_BIGENDIAN) && !MIN_VERSION_array(0,5,6)
/*
 * The workaround can be removed when we drop GHC <= 9.6.3. GHCs after that
 * ship with at least array-0.5.6.0.
 */
#  define ARRAY_BIG_ENDIAN_WORKAROUND 1
# endif

#endif

#endif
