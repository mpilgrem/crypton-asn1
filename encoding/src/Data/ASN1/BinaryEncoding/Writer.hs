{-# LANGUAGE BangPatterns #-}

{- |
Module      : Data.ASN1.BinaryEncoding.Writer
License     : BSD-style
Copyright   : (c) 2010-2013 Vincent Hanquez <vincent@snarc.org>
Stability   : experimental
Portability : unknown

Serialize events for streaming.
-}

module Data.ASN1.BinaryEncoding.Writer
  ( toByteString
  , toLazyByteString
  ) where

import           Data.ASN1.Serialize ( headerSize, pokeHeader, putHeader )
import           Data.ASN1.Types.Lowlevel
                   ( ASN1Event (..), ASN1Header (..), ASN1Length (..) )
import           Data.ByteString ( ByteString )
import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import qualified Data.ByteString.Lazy as L
import qualified Data.ByteString.Unsafe as B
import           Data.Word ( Word8 )
import           Foreign.Marshal.Utils ( copyBytes )
import           Foreign.Ptr ( Ptr, castPtr, plusPtr )

-- | Transform a list of ASN.1 events into a strict bytestring.
--
-- The bytes of 'toLazyByteString', written into one buffer.
toByteString :: [ASN1Event] -> ByteString
toByteString evs = BI.unsafeCreate (size 0 [] evs) (`write` evs)
 where
  -- The headers and contents, checking that each end has a construction
  -- to end. Nothing is written for an end.
  size :: Int -> [()] -> [ASN1Event] -> Int
  size !n _ [] = n
  size !n acc (Header hdr@(ASN1Header _ _ pc _) : xs) =
    size (n + headerSize hdr) (if pc then () : acc else acc) xs
  size !n acc (Primitive bs : xs) = size (n + B.length bs) acc xs
  size !n acc (ConstructionBegin : xs) = size n acc xs
  size !n acc (ConstructionEnd : xs) = case acc of
    []    -> error "malformed stream: end before construction"
    _ : r -> size n r xs

  write :: Ptr Word8 -> [ASN1Event] -> IO ()
  write _ [] = pure ()
  write p (Header hdr : xs) = do
    pokeHeader p hdr
    write (p `plusPtr` headerSize hdr) xs
  write p (Primitive bs : xs) = do
    B.unsafeUseAsCStringLen bs $ \(src, len) -> copyBytes p (castPtr src) len
    write (p `plusPtr` B.length bs) xs
  write p (_ : xs) = write p xs

-- | Transform a list of ASN.1 events into a lazy bytestring.
toLazyByteString :: [ASN1Event] -> L.ByteString
toLazyByteString evs = L.fromChunks $ loop [] evs
 where
  loop _ [] = []
  loop acc (x@(Header (ASN1Header _ _ pc len)):xs) =
    toBs x : loop (if pc then (len == LenIndefinite):acc else acc) xs
  loop acc (ConstructionEnd:xs) = case acc of
    []        -> error "malformed stream: end before construction"
    (True:r)  -> toBs ConstructionEnd : loop r xs
    (False:r) -> loop r xs
  loop acc (x:xs) = toBs x : loop acc xs

  toBs (Header hdr)      = putHeader hdr
  toBs (Primitive bs)    = bs
  toBs ConstructionBegin = B.empty
  toBs ConstructionEnd   = B.empty
