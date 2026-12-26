{-# LANGUAGE BangPatterns #-}
-- |
-- Module       : Data.ByteString.Base64.Internal.W64.Loop
-- Copyright    : (c) 2019-2026 Emily Pillmore
-- License      : BSD-style
--
-- Maintainer   : Emily Pillmore <emilypi@cohomolo.gy>
-- Stability    : Experimental
-- Portability  : portable
--
-- 'Word64'-optimized inner loops
--
module Data.ByteString.Base64.Internal.W64.Loop
( innerLoop
, decodeLoop
, decodeLoopFrom
, decodeLoopNoError
, decodeLoopNoErrorFrom
, lenientLoop
) where


import Data.Bits
import Data.ByteString.Internal
import Data.ByteString.Base64.Internal.Utils
import qualified Data.ByteString.Base64.Internal.W16.Loop as W16
import Data.Text (Text)

import Foreign.ForeignPtr
import Foreign.Ptr
import Foreign.Storable

import GHC.ByteOrder
import GHC.Word


-- | Encoding inner loop. Packs 6 bytes from src pointer into
-- the first 6 bits of 4 'Word12''s (using the encoding table,
-- as 2 'Word12''s ), writing these to the dst pointer.
--
innerLoop
    :: Ptr Word16
    -> Ptr Word64
    -> Ptr Word64
    -> Ptr Word64
    -> (Ptr Word8 -> Ptr Word8 -> IO ByteString)
    -> IO ByteString
innerLoop !etable !sptr !dptr !end finish = go sptr dptr
  where
    go !src !dst
      | plusPtr src 7 >= end =
        W16.innerLoop etable (castPtr src) (castPtr dst) (castPtr end) finish
      | otherwise = do
        !t <- peekWord64BEUnaligned src

        let !a = unsafeShiftR t 52 .&. 0xfff
            !b = unsafeShiftR t 40 .&. 0xfff
            !c = unsafeShiftR t 28 .&. 0xfff
            !d = unsafeShiftR t 16 .&. 0xfff

        !w <- w64_16 <$> peekElemOff etable (fromIntegral a)
        !x <- w64_16 <$> peekElemOff etable (fromIntegral b)
        !y <- w64_16 <$> peekElemOff etable (fromIntegral c)
        !z <- w64_16 <$> peekElemOff etable (fromIntegral d)

        -- The four 16-bit table entries must land in memory in source
        -- order, so their placement within the word depends on byte order.
        let !xx = case targetByteOrder of
              LittleEndian -> w
                .|. unsafeShiftL x 16
                .|. unsafeShiftL y 32
                .|. unsafeShiftL z 48
              BigEndian -> z
                .|. unsafeShiftL y 16
                .|. unsafeShiftL x 32
                .|. unsafeShiftL w 48

        poke dst (fromIntegral xx)

        go (plusPtr src 6) (plusPtr dst 8)
{-# inline innerLoop #-}

-- The source pointer advances by 6 bytes, so it is not 8-byte aligned in
-- general. A direct 64-bit load faults on some architectures (e.g. armhf),
-- so read the eight bytes individually and assemble them big-endian.
peekWord64BEUnaligned :: Ptr Word64 -> IO Word64
peekWord64BEUnaligned p = do
    let bp = castPtr p :: Ptr Word8
    b0 <- peekByteOff bp 0 :: IO Word8
    b1 <- peekByteOff bp 1 :: IO Word8
    b2 <- peekByteOff bp 2 :: IO Word8
    b3 <- peekByteOff bp 3 :: IO Word8
    b4 <- peekByteOff bp 4 :: IO Word8
    b5 <- peekByteOff bp 5 :: IO Word8
    b6 <- peekByteOff bp 6 :: IO Word8
    b7 <- peekByteOff bp 7 :: IO Word8
    return $! (fromIntegral b0 `unsafeShiftL` 56)
      .|. (fromIntegral b1 `unsafeShiftL` 48)
      .|. (fromIntegral b2 `unsafeShiftL` 40)
      .|. (fromIntegral b3 `unsafeShiftL` 32)
      .|. (fromIntegral b4 `unsafeShiftL` 24)
      .|. (fromIntegral b5 `unsafeShiftL` 16)
      .|. (fromIntegral b6 `unsafeShiftL` 8)
      .|. fromIntegral b7
{-# inline peekWord64BEUnaligned #-}

decodeLoop
    :: Ptr Word8
        -- ^ decode lookup table
    -> Ptr Word8
        -- ^ src pointer
    -> Ptr Word8
        -- ^ dst pointer
    -> Ptr Word8
        -- ^ end of src ptr
    -> ForeignPtr Word8
        -- ^ dst foreign ptr (for consing bs)
    -> IO (Either Text ByteString)
decodeLoop = W16.decodeLoop
{-# inline decodeLoop #-}

decodeLoopFrom
    :: Ptr Word8
    -> Ptr Word8
    -> Ptr Word8
    -> Ptr Word8
    -> ForeignPtr Word8
    -> Int
    -> IO (Either Text ByteString)
decodeLoopFrom = W16.decodeLoopFrom
{-# INLINE decodeLoopFrom #-}

decodeLoopNoError
    :: Ptr Word8
        -- ^ decode lookup table
    -> Ptr Word8
        -- ^ src pointer
    -> Ptr Word8
        -- ^ dst pointer
    -> Ptr Word8
        -- ^ end of src ptr
    -> ForeignPtr Word8
        -- ^ dst foreign ptr (for consing bs)
    -> IO ByteString
decodeLoopNoError = W16.decodeLoopNoError
{-# inline decodeLoopNoError #-}

decodeLoopNoErrorFrom
    :: Ptr Word8
    -> Ptr Word8
    -> Ptr Word8
    -> Ptr Word8
    -> ForeignPtr Word8
    -> Int
    -> IO ByteString
decodeLoopNoErrorFrom = W16.decodeLoopNoErrorFrom
{-# INLINE decodeLoopNoErrorFrom #-}

lenientLoop
    :: Ptr Word8
        -- ^ decode lookup table
    -> Ptr Word8
        -- ^ src pointer
    -> Ptr Word8
        -- ^ dst pointer
    -> Ptr Word8
        -- ^ end of src ptr
    -> ForeignPtr Word8
        -- ^ dst foreign ptr (for consing bs)
    -> IO ByteString
lenientLoop = W16.lenientLoop
