{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP          #-}

{- |
Module      : Data.ASN1.Serialize
License     : BSD-style
Copyright   : (c) 2010-2013 Vincent Hanquez <vincent@snarc.org>
Stability   : experimental
Portability : unknown
-}

module Data.ASN1.Serialize
  ( getHeader
  , putHeader
  , headerSize
  , pokeHeader
  ) where

import           Control.Monad ( when )
import           Data.ASN1.Get ( Get, getBytes, getWord8 )
import           Data.ASN1.Types.Lowlevel
                   ( ASN1Class, ASN1Header (..), ASN1Length (..), ASN1Tag )
import           Data.Bits ( (.&.), (.|.), clearBit, shiftL, shiftR, testBit )
import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import           Foreign.Ptr ( Ptr, plusPtr )
import           Foreign.Storable ( pokeByteOff )
import           Data.Word ( Word8 )

-- | Parse an ASN1 header.
getHeader :: Get ASN1Header
getHeader = do
  (cl, pc, t1) <- parseFirstWord <$> getWord8
  tag <- if t1 == 0x1f then getTagLong else pure t1
  ASN1Header cl tag pc <$> getLength

-- | Parse the first word of an header.
parseFirstWord :: Word8 -> (ASN1Class, Bool, ASN1Tag)
parseFirstWord w = (cl, pc, t1)
 where
  cl = toEnum $ fromIntegral (w `shiftR` 6)
  pc = testBit w 5
  t1 = fromIntegral (w .&. 0x1f)

{- when the first tag is 0x1f, the tag is in long form, where
 - we get bytes while the 7th bit is set. -}
getTagLong :: Get ASN1Tag
getTagLong = do
  t <- fromIntegral <$> getWord8
  when (t == 0x80) $ fail "non canonical encoding of long tag"
  if testBit t 7
    then loop (clearBit t 7)
    else pure t
 where
  loop n = do
    t <- fromIntegral <$> getWord8
    if testBit t 7
      then loop (n `shiftL` 7 + clearBit t 7)
      else pure (n `shiftL` 7 + t)

{- get the asn1 length which is either short form if 7th bit is not set,
 - indefinite form is the 7 bit is set and every other bits clear,
 - or long form otherwise, where the next bytes will represent the length
 -}
getLength :: Get ASN1Length
getLength = do
  l1 <- fromIntegral <$> getWord8
  if testBit l1 7
    then case clearBit l1 7 of
      0   -> pure LenIndefinite
      len -> do
        lw <- getBytes len
        pure (LenLong len $ uintbs lw)
    else
      pure (LenShort l1)
 where
  {- uintbs return the unsigned int represented by the bytes -}
  uintbs = B.foldl (\acc n -> (acc `shiftL` 8) + fromIntegral n) 0

-- | putIdentifier encode an ASN1 Identifier into a marshalled value.
putHeader :: ASN1Header -> B.ByteString
putHeader hdr = BI.unsafeCreate (headerSize hdr) (`pokeHeader` hdr)

-- | The number of bytes of 'putHeader'. Fails as 'putHeader' does on a
-- length that cannot be encoded.
headerSize :: ASN1Header -> Int
headerSize (ASN1Header _ tag _ len) = 1 + tagSize + lengthSize len
 where
  tagSize = if tag < 0x1f then 0 else varSize tag

-- | Write the bytes of 'putHeader'.
pokeHeader :: Ptr Word8 -> ASN1Header -> IO ()
pokeHeader p (ASN1Header cl tag pc len) = do
  pokeByteOff p 0 word1
  if tag < 0x1f
    then pokeLength (p `plusPtr` 1) len
    else do
      let n = varSize tag
      pokeVar (p `plusPtr` 1) n tag
      pokeLength (p `plusPtr` (1 + n)) len
 where
  cli = shiftL (fromIntegral $ fromEnum cl) 6
  pcval = shiftL (if pc then 0x1 else 0x0) 5
  tag0 = if tag < 0x1f then fromIntegral tag else 0x1f
  word1 = cli .|. pcval .|. tag0 :: Word8

-- | The number of bytes of the base-128 encoding of a long tag: none for zero or less.
varSize :: Int -> Int
varSize = go 0
 where
  go !n x
    | x <= 0    = n
    | otherwise = go (n + 1) (x `shiftR` 7)

-- | Write the 'varSize' bytes of the base-128 encoding of a long tag.
pokeVar :: Ptr Word8 -> Int -> Int -> IO ()
pokeVar p n x = go (n - 1) x
 where
  go !k !v
    | k < 0     = pure ()
    | otherwise = do
        let more = if k == n - 1 then 0 else 0x80
        pokeByteOff p k (fromIntegral (v .&. 0x7f) .|. more :: Word8)
        go (k - 1) (v `shiftR` 7)

lengthSize :: ASN1Length -> Int
lengthSize (LenShort i)
  | i < 0 || i > 0x7f = error "putLength: short length is not between 0x0 and 0x80"
  | otherwise         = 1
lengthSize (LenLong _ i)
  | i < 0     = error "putLength: long length is negative"
  | otherwise = 1 + uintSize i
lengthSize LenIndefinite = 1

-- | The number of bytes of a non-negative Int, big-endian, at least one.
uintSize :: Int -> Int
uintSize i = if i <= 0xff then 1 else 1 + uintSize (i `shiftR` 8)

pokeLength :: Ptr Word8 -> ASN1Length -> IO ()
pokeLength p l = case l of
  LenShort i -> pokeByteOff p 0 (fromIntegral i :: Word8)
  LenLong _ i -> do
    let n = uintSize i
    pokeByteOff p 0 (fromIntegral n .|. 0x80 :: Word8)
    let go k !v
          | k < 1     = pure ()
          | otherwise = do
              pokeByteOff p k (fromIntegral v :: Word8)
              go (k - 1) (v `shiftR` 8)
    go n i
  LenIndefinite -> pokeByteOff p 0 (0x80 :: Word8)
