{-# LANGUAGE BangPatterns        #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- |
Module      : Data.ASN1.BinaryEncoding.Decode
License     : BSD-style
Stability   : experimental
Portability : unknown

Decoding of a BER or DER stream into values in a single strict pass over a
strict bytestring.

The result is that of splitting the stream into events with the
incremental event parser, 'Data.ASN1.BinaryEncoding.Parse.runParseState',
and then pairing the events into values, including which error is reported when there are several: an error
in the structure of the stream (and an incomplete stream) is reported in
preference to an error in a value or a header the policy refuses, which is
reported in preference to any later one of its kind. Once a value error is
found, the rest of the stream is only checked for structure.
-}

module Data.ASN1.BinaryEncoding.Decode
  ( decodeValues
  , decodeReprs
  , decodeEvents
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

-- | The loop carries the values so far, most recent first, and the first
-- value error, if any: once there is one, values are no longer kept and the
-- rest of the input is only checked for structure.
decodeWith :: forall a.
     (ASN1Header -> ASN1ConstructionType -> a)
  -> (ASN1Header -> ASN1 -> ByteString -> a)
  -> (ASN1ConstructionType -> a)
  -> (ASN1Header -> Maybe ASN1Error)
  -> ByteString
  -> Either ASN1Error [a]
decodeWith onStart onPrim onEnd checkHeader input = go 0 [] [] Nothing
 where
  !len = B.length input

  -- Read the next header at position i.
  go :: Int -> [Frame] -> [a] -> Maybe ASN1Error -> Either ASN1Error [a]
  go !i stack acc err
    | i >= len = case stack of
        [] -> case err of
          Nothing -> Right (reverse acc)
          Just e  -> Left e
        _  -> Left ParsingPartial
    | otherwise = case readHeader input len i of
        HeaderPartial -> Left ParsingPartial
        HeaderFail j -> Left (headerFail j)
        HeaderOk hdr@(ASN1Header cl tag pc hlen) j
          | cl == Universal && tag == 0 -> case stack of
              [] -> go j stack acc err
              Definite _ _ : _ -> Left StreamUnexpectedEOC
              Indefinite ct : rest -> terminate j rest (emit (onEnd ct) acc err) err
          | pc ->
              let ct = construction hdr
                  stack' = frame ct hlen j : stack
              in  case err of
                    Just _ -> terminate j stack' acc err
                    Nothing -> case checkHeader hdr of
                      Nothing -> terminate j stack' (onStart hdr ct : acc) err
                      e       -> terminate j stack' [] e
          | otherwise -> case hlen of
              LenIndefinite -> Left StreamInfinitePrimitive
              LenShort n -> primitive hdr j (fromIntegral n) stack acc err
              LenLong _ n -> primitive hdr j (fromIntegral n) stack acc err

  -- A primitive whose header ends at j, with the length its header gives.
  primitive :: ASN1Header -> Int -> Word64 -> [Frame] -> [a] -> Maybe ASN1Error
            -> Either ASN1Error [a]
  primitive hdr !j plen stack acc err
    | plen == 0 =
        -- The event parser read the header and the empty contents as one.
        value hdr B.empty j stack acc err
    | otherwise =
        -- The event parser read the header, ended any construction that
        -- ends with it, and then read the contents: a construction ended
        -- between a header and its contents is an unexpected situation,
        -- and their End values are not emitted.
        let !ended = endsAt (fromIntegral j) stack 0
            n = fromIntegral plen :: Int
        in  if ended < 0 then Left StreamConstructionWrongSize else
            let stack' = drop ended stack
                next !k p
                  | ended == 0 = value hdr p k stack' acc err
                  | otherwise = case err of
                      Nothing -> terminate k stack' []
                        (Just (StreamUnexpectedSituation (show (Header hdr))))
                      Just _ -> terminate k stack' acc err
            in  if n <= 0
                  then
                    -- As the event parser reads this case.
                    if j >= len then Left ParsingPartial else next j B.empty
                  else if n > len - j
                    then Left ParsingPartial
                    else next (j + n) (B.unsafeTake n (B.unsafeDrop j input))

  -- Decode a primitive's contents p, which end at position k, and continue.
  value :: ASN1Header -> ByteString -> Int -> [Frame] -> [a] -> Maybe ASN1Error
        -> Either ASN1Error [a]
  value hdr p !k stack acc err = case err of
    Just _ -> terminate k stack acc err
    Nothing -> case checkHeader hdr of
      Just e -> terminate k stack [] (Just e)
      Nothing -> case decodePrimitive hdr p of
        Left e  -> terminate k stack [] (Just e)
        Right v -> terminate k stack (onPrim hdr v p : acc) err

  -- End every construction that ends at position i, then continue.
  terminate :: Int -> [Frame] -> [a] -> Maybe ASN1Error -> Either ASN1Error [a]
  terminate !i stack acc err = case stack of
    Definite end ct : rest
      | pos > end  -> Left StreamConstructionWrongSize
      | pos == end -> terminate i rest (emit (onEnd ct) acc err) err
    _ -> go i stack acc err
   where
    pos = fromIntegral i :: Word64
{-# INLINE decodeWith #-}

-- | Split a stream into events, as the incremental event parser,
-- 'Data.ASN1.BinaryEncoding.Parse.runParseState', does when given the whole
-- stream at once.
decodeEvents :: ByteString -> Either ASN1Error [ASN1Event]
decodeEvents input = go 0 [] []
 where
  !len = B.length input

  -- Read the next header at position i. The events so far are most recent
  -- first.
  go :: Int -> [Frame] -> [ASN1Event] -> Either ASN1Error [ASN1Event]
  go !i stack acc
    | i >= len = case stack of
        [] -> Right (reverse acc)
        _  -> Left ParsingPartial
    | otherwise = case readHeader input len i of
        HeaderPartial -> Left ParsingPartial
        HeaderFail j -> Left (headerFail j)
        HeaderOk hdr@(ASN1Header cl tag pc hlen) j
          | cl == Universal && tag == 0 -> case stack of
              [] -> go j stack acc
              Definite _ _ : _ -> Left StreamUnexpectedEOC
              Indefinite _ : rest -> terminate j rest (ConstructionEnd : acc)
          | pc -> terminate j (frame (construction hdr) hlen j : stack)
                    (ConstructionBegin : Header hdr : acc)
          | otherwise -> case hlen of
              LenIndefinite -> Left StreamInfinitePrimitive
              LenShort n -> primitive hdr j (fromIntegral n) stack acc
              LenLong _ n -> primitive hdr j (fromIntegral n) stack acc

  -- A primitive whose header ends at j, with the length its header gives.
  primitive :: ASN1Header -> Int -> Word64 -> [Frame] -> [ASN1Event]
            -> Either ASN1Error [ASN1Event]
  primitive hdr !j plen stack acc
    | plen == 0 = terminate j stack (Primitive B.empty : Header hdr : acc)
    | otherwise =
        -- The event parser reads the header, ends any construction that
        -- ends with it, and then reads the contents.
        let !ended = endsAt (fromIntegral j) stack 0
            n = fromIntegral plen :: Int
        in  if ended < 0 then Left StreamConstructionWrongSize else
            let stack' = drop ended stack
                acc' = ends ended (Header hdr : acc)
            in  if n <= 0
                  then
                    -- As the event parser reads this case.
                    if j >= len
                      then Left ParsingPartial
                      else terminate j stack' (Primitive B.empty : acc')
                  else if n > len - j
                    then Left ParsingPartial
                    else terminate (j + n) stack'
                           (Primitive (B.unsafeTake n (B.unsafeDrop j input)) : acc')

  -- End every construction that ends at position i, then continue.
  terminate :: Int -> [Frame] -> [ASN1Event] -> Either ASN1Error [ASN1Event]
  terminate !i stack acc = case stack of
    Definite end _ : rest
      | pos > end  -> Left StreamConstructionWrongSize
      | pos == end -> terminate i rest (ConstructionEnd : acc)
    _ -> go i stack acc
   where
    pos = fromIntegral i :: Word64

  ends :: Int -> [ASN1Event] -> [ASN1Event]
  ends 0 acc  = acc
  ends !k acc = ends (k - 1) (ConstructionEnd : acc)

-- | The error for a non-canonical long tag read up to position j.
headerFail :: Int -> ASN1Error
headerFail j = ParsingHeaderFail
  (show (fromIntegral j :: Word64)
    ++ ":Failed reading: non canonical encoding of long tag")

-- | The frame of a construction whose header, with the given length, ends
-- at position j.
frame :: ASN1ConstructionType -> ASN1Length -> Int -> Frame
frame ct hlen j = case hlen of
  LenIndefinite -> Indefinite ct
  LenShort n    -> Definite (fromIntegral j + fromIntegral n) ct
  LenLong _ n   -> Definite (fromIntegral j + fromIntegral n) ct
{-# INLINE frame #-}

-- | The number of constructions ending at a position, from the innermost,
-- or -1 if the innermost one not ending there ends before it.
endsAt :: Word64 -> [Frame] -> Int -> Int
endsAt !pos (Definite end _ : rest) !n
  | pos > end  = -1
  | pos == end = endsAt pos rest (n + 1)
endsAt _ _ n = n

emit :: a -> [a] -> Maybe ASN1Error -> [a]
emit v acc Nothing = v : acc
emit _ acc _       = acc
{-# INLINE emit #-}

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
