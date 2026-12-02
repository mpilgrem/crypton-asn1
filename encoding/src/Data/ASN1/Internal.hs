{-# LANGUAGE BangPatterns  #-}
{-# LANGUAGE CPP           #-}
{-# LANGUAGE MagicHash     #-}
{-# LANGUAGE UnboxedTuples #-}

-- The extensions are used only with GHC 9.0 and later (ghc-bignum).
{- HLINT ignore "Unused LANGUAGE pragma" -}

{- |
Module      : Data.ASN1.Internal
License     : BSD-style
Copyright   : (c) 2010-2013 Vincent Hanquez <vincent@snarc.org>
Stability   : experimental
Portability : unknown
-}

module Data.ASN1.Internal
  ( uintOfBytes
  , intOfBytes
  , bytesOfUInt
  , bytesOfInt
  , integerOfBytes
  , bytesOfInteger
  , naturalOfBytes
  , magnitudeBytes
  , putVarEncodingIntegral
  ) where

import           Data.Bits
                   ( Bits, (.&.), (.|.), complement, shiftL, shiftR, testBit )
import           Data.ByteString ( ByteString )
import qualified Data.ByteString as B
import           Data.List.NonEmpty ( NonEmpty (..), (<|) )
import qualified Data.List.NonEmpty as NE
import           Data.Word ( Word8 )
#if MIN_VERSION_base(4,15,0)
import qualified Data.ByteString.Internal as BI
import qualified Data.ByteString.Unsafe as B
import           Data.Bits ( bit )
import           Foreign.Ptr ( plusPtr )
import           Foreign.Storable ( peekByteOff, pokeByteOff )
import           GHC.Exts ( Int (..), Ptr (..), int2Word#, word2Int# )
import           GHC.Num.Integer
                   ( integerFromAddr, integerSizeInBase#, integerToAddr )
import           System.IO.Unsafe ( unsafeDupablePerformIO )
import           Control.Monad ( forM_, when )
#endif

-- | Helper function while base < 4.15.0.0 (GHC < 9.0.1) is supported.
singletonNE :: a -> NonEmpty a
#if MIN_VERSION_base(4,15,0)
singletonNE = NE.singleton
#else
singletonNE a = a :| []
#endif

-- | Returns the number of bytes and the unsigned integer represented by the
-- bytes.
uintOfBytes :: ByteString -> (Int, Integer)
uintOfBytes b =
  (B.length b, B.foldl (\acc n -> (acc `shiftL` 8) + fromIntegral n) 0 b)

--bytesOfUInt i = B.unfoldr (\x -> if x == 0 then Nothing else Just (fromIntegral (x .&. 0xff), x `shiftR` 8)) i
bytesOfUInt :: Integer -> NonEmpty Word8
bytesOfUInt x = NE.reverse (list x)
 where
  list i = if i <= 0xff
    then singletonNE (fromIntegral i)
    else (fromIntegral i .&. 0xff) <| list (i `shiftR` 8)

-- | Returns the number of bytes in the list and the represented integer by a
-- two's completement list of bytes.
intOfBytes :: ByteString -> (Int, Integer)
intOfBytes b
  | B.length b == 0   = (0, 0)
  | otherwise         = (len, if isNeg then -(maxIntLen - v + 1) else v)
 where
  (len, v)  = uintOfBytes b
  maxIntLen = 2 ^ (8 * len) - 1
  isNeg     = testBit (B.head b) 7

-- | Convert an integer into a two's completemented list of bytes.
bytesOfInt :: Integer -> NonEmpty Word8
bytesOfInt i
  | i > 0     = if testBit (NE.head uints) 7 then 0 <| uints else uints
  | i == 0    = singletonNE 0
  | otherwise = if testBit (NE.head nints) 7 then nints else 0xff <| nints
 where
  uints = bytesOfUInt (abs i)
  nints = NE.reverse $ plusOne $ NE.reverse $ NE.map complement uints
  plusOne (0xff :| []) = 0 :| [1]
  plusOne (0xff :| (x : xs)) = 0 <| plusOne (x :| xs)
  plusOne (x :| xs) = (x + 1) :| xs

{- ASN1 often uses a particular kind of 7-bit encoding of integers like
   in the case of long tags or encoding of integer component of OID's.
   Use this function for such an encoding. Assumes a positive integer.

   Here is the description of the algorithm of the above encoding:

   1. The integer is chunked up into 7-bit groups. Each of these 7bit
      chunks are encoded as a single octet.

   2. All the octets except the last one has its 8th bit set.
-}
putVarEncodingIntegral :: (Bits i, Integral i) => i -> ByteString
putVarEncodingIntegral i = B.reverse $ B.unfoldr genOctets (i, True)
 where
  genOctets (x, first)
    | x > 0     =
        let out = fromIntegral (x .&. 0x7F) .|. (if first then 0 else 0x80)
        in  Just (out, (shiftR x 7, False))
    | otherwise = Nothing

-- | The integer whose two's complement big-endian representation is the
-- given bytes (zero for no bytes). The same as @snd . intOfBytes@, in time
-- linear in the number of bytes.
integerOfBytes :: ByteString -> Integer
#if MIN_VERSION_base(4,15,0)
integerOfBytes b
  | n == 0 = 0
  | n <= 7 = signed (B.foldl' (\acc w -> (acc `shiftL` 8) .|. fromIntegral w) (0 :: Int) b)
  | otherwise = signed (unsignedOfBytes b)
 where
  n = B.length b
  isNeg = testBit (B.unsafeHead b) 7
  signed :: Integral a => a -> Integer
  signed v
    | isNeg     = toInteger v - bit (8 * n)
    | otherwise = toInteger v
  {-# INLINE signed #-}

-- | Big-endian unsigned import of a non-empty bytestring.
unsignedOfBytes :: ByteString -> Integer
unsignedOfBytes b = unsafeDupablePerformIO $
  B.unsafeUseAsCStringLen b $ \(Ptr addr, I# len) ->
    integerFromAddr (int2Word# len) addr 1#
#else
integerOfBytes = snd . intOfBytes
#endif

-- | The shortest two's complement big-endian representation of an integer:
-- the bytes of 'bytesOfInt', in time linear in their number.
bytesOfInteger :: Integer -> ByteString
#if MIN_VERSION_base(4,15,0)
bytesOfInteger i
  | i >= 0    = export False i
  | otherwise = export True (negate i - 1)
 where
  -- A non-negative i is m's bytes, with a leading 0x00 when the top bit of
  -- the first is set. A negative i is the complement of the bytes of
  -- m = -i - 1, with a leading 0xff when the top bit of the first of m's
  -- bytes is set.
  export :: Bool -> Integer -> ByteString
  export complemented m
    | m == 0 = B.singleton (if complemented then 0xff else 0)
    | otherwise =
        let !nb = I# (word2Int# (integerSizeInBase# 256## m))
            !lead = if testBit m (8 * nb - 1) then 1 else 0
        in  BI.unsafeCreate (nb + lead) $ \p -> do
              pokeByteOff p 0 (if complemented then 0xff else 0 :: Word8)
              let !(Ptr dst) = p `plusPtr` lead
              _ <- integerToAddr m dst 1#
              when complemented $
                forM_ [lead .. lead + nb - 1] $ \k -> do
                  w <- peekByteOff p k :: IO Word8
                  pokeByteOff p k (complement w)
#else
bytesOfInteger = B.pack . NE.toList . bytesOfInt
#endif

-- | The non-negative integer whose big-endian representation is the given
-- bytes (zero for none), in time linear in their number with GHC 9.0 and
-- later.
naturalOfBytes :: ByteString -> Integer
#if MIN_VERSION_base(4,15,0)
naturalOfBytes b
  | B.null b  = 0
  | otherwise = unsignedOfBytes b
#else
naturalOfBytes = B.foldl' (\acc w -> (acc `shiftL` 8) .|. fromIntegral w) 0
#endif

-- | The big-endian bytes of a positive integer, with no leading zero byte.
magnitudeBytes :: Integer -> ByteString
#if MIN_VERSION_base(4,15,0)
magnitudeBytes m =
  let !nb = I# (word2Int# (integerSizeInBase# 256## m))
  in  BI.unsafeCreate nb $ \p -> do
        let !(Ptr dst) = p
        _ <- integerToAddr m dst 1#
        pure ()
#else
magnitudeBytes = B.pack . NE.toList . bytesOfUInt
#endif
