{-# LANGUAGE BangPatterns        #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- |
Module      : Data.ASN1.BinaryEncoding.Decode
License     : BSD-style
Stability   : experimental
Portability : unknown

Decoding of a BER or DER stream into values in a single strict pass over a
strict bytestring.

The result is that of splitting the stream into events with
'Data.ASN1.BinaryEncoding.Parse.parseLBS' and then pairing the events into
values, including which error is reported when there are several: an error
in the structure of the stream (and an incomplete stream) is reported in
preference to an error in a value or a header the policy refuses, which is
reported in preference to any later one of its kind. Once a value error is
found, the rest of the stream is only checked for structure.
-}

module Data.ASN1.BinaryEncoding.Decode
  ( decodeValues
  , decodeReprs
  ) where

import           Data.ASN1.Error ( ASN1Error (..) )
import           Data.ASN1.Prim ( decodePrimitive )
import           Data.ASN1.Stream ( ASN1Repr )
import           Data.ASN1.Types ( ASN1 (..), ASN1ConstructionType (..) )
import           Data.ASN1.Types.Lowlevel
                   ( ASN1Class (..), ASN1Event (..), ASN1Header (..)
                   , ASN1Length (..)
                   )
import           Data.Bits ( (.&.), (.|.), clearBit, shiftL, shiftR, testBit )
import           Data.ByteString ( ByteString )
import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as B
import           Data.Word ( Word64 )

-- | Decode a stream into values.
decodeValues ::
     (ASN1Header -> Maybe ASN1Error) -- ^ Policy check of each header.
  -> ByteString
  -> Either ASN1Error [ASN1]
decodeValues = decodeWith (\_ ct -> Start ct) (\_ v _ -> v) End
{-# INLINE decodeValues #-}

-- | Decode a stream into values, each with the events it was made from.
decodeReprs ::
     (ASN1Header -> Maybe ASN1Error) -- ^ Policy check of each header.
  -> ByteString
  -> Either ASN1Error [ASN1Repr]
decodeReprs = decodeWith
  (\hdr ct -> (Start ct, [Header hdr, ConstructionBegin]))
  (\hdr v p -> (v, [Header hdr, Primitive p]))
  (\ct -> (End ct, [ConstructionEnd]))
{-# INLINE decodeReprs #-}

-- | Where the innermost open construction ends: at a position, or at an
-- end-of-contents (EOC) header. Positions are 'Word64' and wrap as they did
-- in the event parser, so that the same headers are refused.
data Frame
  = Definite !Word64 !ASN1ConstructionType
  | Indefinite !ASN1ConstructionType

data Out a
  = Values ![a]           -- ^ Values so far, most recent first.
  | Failed !ASN1Error     -- ^ The first value error.

decodeWith :: forall a.
     (ASN1Header -> ASN1ConstructionType -> a)
  -> (ASN1Header -> ASN1 -> ByteString -> a)
  -> (ASN1ConstructionType -> a)
  -> (ASN1Header -> Maybe ASN1Error)
  -> ByteString
  -> Either ASN1Error [a]
decodeWith onStart onPrim onEnd checkHeader input = go 0 [] (Values [])
 where
  !len = B.length input

  -- Read the next header at position i.
  go :: Int -> [Frame] -> Out a -> Either ASN1Error [a]
  go !i stack out
    | i >= len = case stack of
        [] -> case out of
          Values vs -> Right (reverse vs)
          Failed e  -> Left e
        _  -> Left ParsingPartial
    | otherwise = case readHeader input len i of
        HeaderPartial -> Left ParsingPartial
        HeaderFail j -> Left $ ParsingHeaderFail
          (show (fromIntegral j :: Word64)
            ++ ":Failed reading: non canonical encoding of long tag")
        HeaderOk hdr@(ASN1Header cl tag pc hlen) j
          | cl == Universal && tag == 0 -> case stack of
              [] -> go j stack out
              Definite _ _ : _ -> Left StreamUnexpectedEOC
              Indefinite ct : rest ->
                terminate j rest (emit (onEnd ct) out) go
          | pc ->
              let ct = construction hdr
                  frame = case hlen of
                    LenIndefinite -> Indefinite ct
                    LenShort n    -> Definite (fromIntegral j + fromIntegral n) ct
                    LenLong _ n   -> Definite (fromIntegral j + fromIntegral n) ct
                  out' = case checkHeader hdr of
                    Nothing  -> emit (onStart hdr ct) out
                    Just err -> failWith err out
              in  terminate j (frame : stack) out' go
          | otherwise -> case hlen of
              LenIndefinite -> Left StreamInfinitePrimitive
              LenShort n -> primitive hdr j (fromIntegral n) stack out
              LenLong _ n -> primitive hdr j (fromIntegral n) stack out

  -- A primitive whose header ends at j, with the length its header gives.
  primitive :: ASN1Header -> Int -> Word64 -> [Frame] -> Out a
            -> Either ASN1Error [a]
  primitive hdr !j plen stack out
    | plen == 0 =
        -- The event parser read the header and the empty contents as one.
        terminate j stack (value hdr B.empty out) go
    | otherwise =
        -- The event parser read the header, ended any construction that
        -- ends with it, and then read the contents: a construction ended
        -- between a header and its contents is an unexpected situation.
        terminateCount j stack 0 $ \stack' ended ->
          let out' | ended > (0 :: Int) =
                       failWith (StreamUnexpectedSituation (show (Header hdr))) out
                   | otherwise = out
              n = fromIntegral plen :: Int
          in  if n <= 0
                then
                  -- As the event parser reads this case.
                  if j >= len
                    then Left ParsingPartial
                    else terminate j stack' (valueIfOk ended hdr B.empty out') go
                else if n > len - j
                  then Left ParsingPartial
                  else
                    let p = B.unsafeTake n (B.unsafeDrop j input)
                    in  terminate (j + n) stack'
                          (valueIfOk ended hdr p out') go

  valueIfOk :: Int -> ASN1Header -> ByteString -> Out a -> Out a
  valueIfOk ended hdr p out
    | ended > 0 = out
    | otherwise = value hdr p out

  value :: ASN1Header -> ByteString -> Out a -> Out a
  value _ _ out@(Failed _) = out
  value hdr p out = case checkHeader hdr of
    Just err -> failWith err out
    Nothing -> case decodePrimitive hdr p of
      Left err -> failWith err out
      Right v  -> emit (onPrim hdr v p) out

  -- End every construction that ends at position i, then continue.
  terminate :: Int -> [Frame] -> Out a
            -> (Int -> [Frame] -> Out a -> Either ASN1Error [a])
            -> Either ASN1Error [a]
  terminate !i stack out k = case stack of
    Definite end ct : rest
      | pos > end  -> Left StreamConstructionWrongSize
      | pos == end -> terminate i rest (emit (onEnd ct) out) k
    _ -> k i stack out
   where
    pos = fromIntegral i :: Word64

  -- As 'terminate', for the position between a header and its contents,
  -- counting the constructions it ends. Their End values are not emitted:
  -- the pairing of events fails at the header before them.
  terminateCount :: Int -> [Frame] -> Int
                 -> ([Frame] -> Int -> Either ASN1Error [a])
                 -> Either ASN1Error [a]
  terminateCount !i stack !ended k = case stack of
    Definite end _ : rest
      | pos > end  -> Left StreamConstructionWrongSize
      | pos == end -> terminateCount i rest (ended + 1) k
    _ -> k stack ended
   where
    pos = fromIntegral i :: Word64

emit :: a -> Out a -> Out a
emit v (Values vs) = Values (v : vs)
emit _ out         = out
{-# INLINE emit #-}

failWith :: ASN1Error -> Out a -> Out a
failWith err (Values _) = Failed err
failWith _ out          = out
{-# INLINE failWith #-}

construction :: ASN1Header -> ASN1ConstructionType
construction (ASN1Header Universal 0x10 _ _) = Sequence
construction (ASN1Header Universal 0x11 _ _) = Set
construction (ASN1Header c t _ _)            = Container c t

data HeaderResult
  = HeaderOk !ASN1Header !Int  -- ^ The header, and the position after it.
  | HeaderPartial              -- ^ The input ends within the header.
  | HeaderFail !Int            -- ^ A non-canonical long tag, read up to here.

-- | Read a header at position i, as 'Data.ASN1.Serialize.getHeader' does:
-- tags and lengths are accumulated in an 'Int', and wrap.
readHeader :: ByteString -> Int -> Int -> HeaderResult
readHeader bs !len !i0 =
  let !w = B.unsafeIndex bs i0
      !cl = toEnum (fromIntegral (w `shiftR` 6)) :: ASN1Class
      !pc = testBit w 5
      !t1 = fromIntegral (w .&. 0x1f) :: Int
  in  if t1 == 0x1f then longTag cl pc (i0 + 1) else lengthAt cl t1 pc (i0 + 1)
 where
  longTag cl pc !i
    | i >= len = HeaderPartial
    | otherwise =
        let t = fromIntegral (B.unsafeIndex bs i) :: Int
        in  if t == 0x80
              then HeaderFail (i + 1)
              else if testBit t 7
                then tagLoop cl pc (clearBit t 7) (i + 1)
                else lengthAt cl t pc (i + 1)
  tagLoop cl pc !n !i
    | i >= len = HeaderPartial
    | otherwise =
        let t = fromIntegral (B.unsafeIndex bs i) :: Int
        in  if testBit t 7
              then tagLoop cl pc ((n `shiftL` 7) + clearBit t 7) (i + 1)
              else lengthAt cl ((n `shiftL` 7) + t) pc (i + 1)
  lengthAt cl tag pc !i
    | i >= len = HeaderPartial
    | otherwise =
        let l1 = fromIntegral (B.unsafeIndex bs i) :: Int
        in  if testBit l1 7
              then case clearBit l1 7 of
                0 -> HeaderOk (ASN1Header cl tag pc LenIndefinite) (i + 1)
                k | k > len - (i + 1) -> HeaderPartial
                  | otherwise ->
                      let v = uintAt (i + 1) k 0
                      in  HeaderOk (ASN1Header cl tag pc (LenLong k v)) (i + 1 + k)
              else HeaderOk (ASN1Header cl tag pc (LenShort l1)) (i + 1)
  uintAt :: Int -> Int -> Int -> Int
  uintAt !i !k !acc
    | k == 0 = acc
    | otherwise =
        uintAt (i + 1) (k - 1) ((acc `shiftL` 8) .|. fromIntegral (B.unsafeIndex bs i))
