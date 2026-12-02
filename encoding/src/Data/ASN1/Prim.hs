{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ViewPatterns #-}

{- |
Module      : Data.ASN1.Prim
License     : BSD-style
Copyright   : (c) 2010-2013 Vincent Hanquez <vincent@snarc.org>
Stability   : experimental
Portability : unknown

Tools to read ASN1 primitive (e.g. boolean, int)
-}

module Data.ASN1.Prim
  ( -- * ASN.1 high-level algebraic types
    ASN1 (..)
  , ASN1ConstructionType (..)

  , encodeHeader
  , encodePrimitiveHeader
  , encodePrimitive
  , encodePrimitiveData
  , decodePrimitive
  , encodeConstructed
  , encodeList
  , encodeOne
  , mkSmallestLength

    -- * Marshall an ASN.1 value from a val struct or a strict bytestring
  , getBoolean
  , getInteger
  , getDouble
  , getBitString
  , getOctetString
  , getNull
  , getOID
  , getTime

    -- * Marshall an ASN.1 value to a strict bytestring
  , putTime
  , putInteger
  , putDouble
  , putBitString
  , putString
  , putOID
  ) where

import           Control.Arrow ( first )
import           Control.Monad ( forM_, unless, when )
import           Data.ASN1.BitArray ( BitArray (..), toBitArray )
import           Data.ASN1.Error ( ASN1Error (..) )
import           Data.ASN1.Internal
                   ( bytesOfInteger, intOfBytes, integerOfBytes, magnitudeBytes
                   , naturalOfBytes, uintOfBytes
                   )
import           Data.ASN1.Serialize ( putHeader )
import           Data.ASN1.Stream ( getConstructedEnd )
import           Data.ASN1.Types
                   ( ASN1 (..), ASN1CharacterString (..)
                   , ASN1ConstructionType (..), ASN1StringEncoding (..)
                   , ASN1TimeType (..)
                   )
import           Data.ASN1.Types.Lowlevel
                   ( ASN1Class (..), ASN1Event (..), ASN1Header (..)
                   , ASN1Length (..)
                   )
import           Data.Bits
                   ( (.&.), (.|.), bit, countLeadingZeros, countTrailingZeros
                   , shiftL, shiftR
                   , testBit
                   )
import           Data.ByteString ( ByteString )
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Internal as BI
import qualified Data.List as L
import           Foreign.Ptr ( Ptr, plusPtr )
import           Foreign.Storable ( pokeByteOff )
import qualified Data.ByteString.Unsafe as B
import           Data.Char (ord, isDigit)
import           Data.Hourglass
                   ( Date (..), DateTime (..), NanoSeconds (..), TimeOfDay (..)
                   , TimezoneOffset (..), timeParseE, timePrint, timezone_UTC
                   , todNSec
                   )
import           Data.Maybe ( isJust )
import           Data.Word ( Word64, Word8 )
import           Prelude hiding ( exp, exponent )

encodeHeader :: Bool -> ASN1Length -> ASN1 -> ASN1Header
encodeHeader pc len (Boolean _)                = ASN1Header Universal 0x1 pc len
encodeHeader pc len (IntVal _)                 = ASN1Header Universal 0x2 pc len
encodeHeader pc len (BitString _)              = ASN1Header Universal 0x3 pc len
encodeHeader pc len (OctetString _)            = ASN1Header Universal 0x4 pc len
encodeHeader pc len Null                       = ASN1Header Universal 0x5 pc len
encodeHeader pc len (OID _)                    = ASN1Header Universal 0x6 pc len
encodeHeader pc len (Real _)                   = ASN1Header Universal 0x9 pc len
encodeHeader pc len (Enumerated _)             = ASN1Header Universal 0xa pc len
encodeHeader pc len (ASN1String cs)            = ASN1Header Universal (characterStringType $ characterEncoding cs) pc len
 where
  characterStringType UTF8      = 0xc
  characterStringType Numeric   = 0x12
  characterStringType Printable = 0x13
  characterStringType T61       = 0x14
  characterStringType VideoTex  = 0x15
  characterStringType IA5       = 0x16
  characterStringType Graphic   = 0x19
  characterStringType Visible   = 0x1a
  characterStringType General   = 0x1b
  characterStringType UTF32     = 0x1c
  characterStringType Character = 0x1d
  characterStringType BMP       = 0x1e
encodeHeader pc len (ASN1Time TimeUTC _ _)     = ASN1Header Universal 0x17 pc len
encodeHeader pc len (ASN1Time TimeGeneralized _ _) = ASN1Header Universal 0x18 pc len
encodeHeader pc len (Start Sequence)           = ASN1Header Universal 0x10 pc len
encodeHeader pc len (Start Set)                = ASN1Header Universal 0x11 pc len
encodeHeader pc len (Start (Container tc tag)) = ASN1Header tc tag pc len
encodeHeader pc len (Other tc tag _)           = ASN1Header tc tag pc len
encodeHeader _ _ (End _)                       = error "this should not happen"

encodePrimitiveHeader :: ASN1Length -> ASN1 -> ASN1Header
encodePrimitiveHeader = encodeHeader False

-- | The contents octets of a primitive value, as 'encodePrimitive' encodes
-- them. Fails for 'Start' and 'End'.
encodePrimitiveData :: ASN1 -> ByteString
encodePrimitiveData (Boolean b)         = B.singleton (if b then 0xff else 0)
encodePrimitiveData (IntVal i)          = putInteger i
encodePrimitiveData (BitString bits)    = putBitString bits
encodePrimitiveData (OctetString b)     = putString b
encodePrimitiveData Null                = B.empty
encodePrimitiveData (OID oidv)          = putOID oidv
encodePrimitiveData (Real d)            = putDouble d
encodePrimitiveData (Enumerated i)      = putInteger $ fromIntegral i
encodePrimitiveData (ASN1String cs)     = getCharacterStringRawData cs
encodePrimitiveData (ASN1Time ty ti tz) = putTime ty ti tz
encodePrimitiveData (Other _ _ b)       = b
encodePrimitiveData o                   = error ("not a primitive " ++ show o)

encodePrimitive :: ASN1 -> (Int, [ASN1Event])
encodePrimitive a =
  let b = encodePrimitiveData a
      blen = B.length b
      len = makeLength blen
      hdr = encodePrimitiveHeader len a
  in  (B.length (putHeader hdr) + blen, [Header hdr, Primitive b])
 where
  makeLength len
    | len < 0x80 = LenShort len
    | otherwise  = LenLong (nbBytes len) len
  nbBytes nb = if nb > 255 then 1 + nbBytes (nb `div` 256) else 1

encodeOne :: ASN1 -> (Int, [ASN1Event])
encodeOne (Start _) = error "encode one cannot do start"
encodeOne t         = encodePrimitive t

encodeList :: [ASN1] -> (Int, [ASN1Event])
encodeList []               = (0, [])
encodeList (End _:xs)       = encodeList xs
encodeList (t@(Start _):xs) =
  let (ys, zs) = getConstructedEnd 0 xs
      (llen, lev) = encodeList zs
      (len, ev) = encodeConstructed t ys
  in  (llen + len, ev ++ lev)

encodeList (x:xs)           =
  let (llen, lev) = encodeList xs
      (len, ev)   = encodeOne x
  in  (llen + len, ev ++ lev)

encodeConstructed :: ASN1 -> [ASN1] -> (Int, [ASN1Event])
encodeConstructed c@(Start _) children =
  (tlen, Header h : ConstructionBegin : events ++ [ConstructionEnd])
 where
  (clen, events) = encodeList children
  len = mkSmallestLength clen
  h = encodeHeader True len c
  tlen = B.length (putHeader h) + clen

encodeConstructed _ _ = error "not a start node"

mkSmallestLength :: Int -> ASN1Length
mkSmallestLength i
  | i < 0x80  = LenShort i
  | otherwise = LenLong (nbBytes i) i
 where
  nbBytes nb = if nb > 255 then 1 + nbBytes (nb `div` 256) else 1

type ASN1Ret = Either ASN1Error ASN1

decodePrimitive :: ASN1Header -> B.ByteString -> ASN1Ret
decodePrimitive (ASN1Header Universal 0x1 _ _) p  = getBoolean False p
decodePrimitive (ASN1Header Universal 0x2 _ _) p  = getInteger p
decodePrimitive (ASN1Header Universal 0x3 _ _) p  = getBitString p
decodePrimitive (ASN1Header Universal 0x4 _ _) p  = getOctetString p
decodePrimitive (ASN1Header Universal 0x5 _ _) p  = getNull p
decodePrimitive (ASN1Header Universal 0x6 _ _) p  = getOID p
decodePrimitive (ASN1Header Universal 0x7 _ _) _  = Left $ TypeNotImplemented "Object Descriptor"
decodePrimitive (ASN1Header Universal 0x8 _ _) _  = Left $ TypeNotImplemented "External"
decodePrimitive (ASN1Header Universal 0x9 _ _) p  = getDouble p
decodePrimitive (ASN1Header Universal 0xa _ _) p  = getEnumerated p
decodePrimitive (ASN1Header Universal 0xb _ _) _  = Left $ TypeNotImplemented "EMBEDDED PDV"
decodePrimitive (ASN1Header Universal 0xc _ _) p  = getCharacterString UTF8 p
decodePrimitive (ASN1Header Universal 0xd _ _) _  = Left $ TypeNotImplemented "RELATIVE-OID"
decodePrimitive (ASN1Header Universal 0x10 _ _) _ = Left $ TypePrimitiveInvalid "sequence"
decodePrimitive (ASN1Header Universal 0x11 _ _) _ = Left $ TypePrimitiveInvalid "set"
decodePrimitive (ASN1Header Universal 0x12 _ _) p = getCharacterString Numeric p
decodePrimitive (ASN1Header Universal 0x13 _ _) p = getCharacterString Printable p
decodePrimitive (ASN1Header Universal 0x14 _ _) p = getCharacterString T61 p
decodePrimitive (ASN1Header Universal 0x15 _ _) p = getCharacterString VideoTex p
decodePrimitive (ASN1Header Universal 0x16 _ _) p = getCharacterString IA5 p
decodePrimitive (ASN1Header Universal 0x17 _ _) p = getTime TimeUTC p
decodePrimitive (ASN1Header Universal 0x18 _ _) p = getTime TimeGeneralized p
decodePrimitive (ASN1Header Universal 0x19 _ _) p = getCharacterString Graphic p
decodePrimitive (ASN1Header Universal 0x1a _ _) p = getCharacterString Visible p
decodePrimitive (ASN1Header Universal 0x1b _ _) p = getCharacterString General p
decodePrimitive (ASN1Header Universal 0x1c _ _) p = getCharacterString UTF32 p
decodePrimitive (ASN1Header Universal 0x1d _ _) p = getCharacterString Character p
decodePrimitive (ASN1Header Universal 0x1e _ _) p = getCharacterString BMP p
decodePrimitive (ASN1Header tc        tag  _ _) p = Right $ Other tc tag p

getBoolean :: Bool -> ByteString -> Either ASN1Error ASN1
getBoolean isDer s =
  if B.length s == 1
    then case B.head s of
      0    -> Right (Boolean False)
      0xff -> Right (Boolean True)
      _    -> if isDer
        then Left $ PolicyFailed "DER" "boolean value not canonical"
        else Right (Boolean True)
    else
      Left $ TypeDecodingFailed "boolean: length not within bound"

-- | Parse a value bytestring and get the integer out of the two  complement
-- encoded bytes.
getInteger :: ByteString -> Either ASN1Error ASN1
{-# INLINE getInteger #-}
getInteger s = IntVal <$> getIntegerRaw "integer" s

-- | Parse an enumerated value the same way that integer values are parsed.
getEnumerated :: ByteString -> Either ASN1Error ASN1
{-# INLINE getEnumerated #-}
getEnumerated s = Enumerated <$> getIntegerRaw "enumerated" s

-- | According to X.690 section 8.4 integer and enumerated values should be
-- encoded the same way.
getIntegerRaw :: String -> ByteString -> Either ASN1Error Integer
getIntegerRaw typestr s
  | B.length s == 0 = Left . TypeDecodingFailed $ typestr ++ ": null encoding"
  | B.length s == 1 = Right $ integerOfBytes s
  | otherwise =
      if (v1 == 0xff && testBit v2 7) || (v1 == 0x0 && not ( testBit v2 7))
        then Left . TypeDecodingFailed $ typestr ++ ": not shortest encoding"
        else Right $ integerOfBytes s
 where
  v1 = s `B.index` 0
  v2 = s `B.index` 1

getDouble :: ByteString -> Either ASN1Error ASN1
getDouble s = Real <$> getDoubleRaw s

getDoubleRaw :: ByteString -> Either ASN1Error Double
getDoubleRaw s
  | B.null s  = Right 0
getDoubleRaw s@(B.unsafeHead -> h)
  | h == 0x40 = Right $! (1/0)  -- Infinity
  | h == 0x41 = Right $! (-(1/0)) -- -Infinity
  | h == 0x42 = Right $! (0/0)  -- NaN
  | otherwise = do
      let len = B.length s
      base <- case (h `testBit` 5, h `testBit` 4) of
        -- extract bits 5,4 for the base
        (False, False) -> pure 2
        (False, True)  -> pure 8
        (True,  False) -> pure 16
        _ ->
          Left . TypeDecodingFailed $ "real: invalid base detected"
      -- check bit 6 for the sign
      let mkSigned = if h `testBit` 6 then negate else id
      -- extract bits 3,2 for the scaling factor
      let scaleFactor = (h .&. 0x0c) `shiftR` 2
      expLength <- getExponentLength len h s
      -- 1 byte for the header, expLength for the exponent, and at least 1 byte for the mantissa
      unless (len > 1 + fromIntegral expLength) $
        Left . TypeDecodingFailed $
          "real: not enough input for exponent and mantissa"
      let (_, exp'') = intOfBytes $
            B.unsafeTake (fromIntegral expLength) $ B.unsafeDrop 1 s
      let exp' = case base :: Int of
                   2 -> exp''
                   8 -> 3 * exp''
                   _ -> 4 * exp'' -- must be 16
          exponent = exp' - fromIntegral scaleFactor
          -- whatever is leftover is the mantissa, unsigned
          (_, mantissa) = uintOfBytes $ B.unsafeDrop (1 + fromIntegral expLength) s
      Right $! encodeFloat (mkSigned $ toInteger mantissa) (fromIntegral exponent)

getExponentLength :: Int -> Word8 -> ByteString -> Either ASN1Error Word8
getExponentLength len h s =
  case h .&. 0x03 of
    l | l == 0x03 -> do
          unless (len > 1) $
            Left . TypeDecodingFailed $
              "real: not enough input to decode exponent length"
          pure $ B.unsafeIndex s 1
      | otherwise -> pure $ l + 1

getBitString :: ByteString -> Either ASN1Error ASN1
getBitString s = case B.uncons s of
  Nothing -> Left $ TypeDecodingFailed "bitstring: no data"
  Just (toSkip, xs) ->
    let toSkip' = if toSkip >= 48 && toSkip <= 48 + 7
          then toSkip - fromIntegral ( ord '0')
          else toSkip
    in  if toSkip' >= 0 && toSkip' <= 7
          -- X.690 8.6.2.3: with no subsequent octets, the number of unused
          -- bits is zero.
          then if B.null xs && toSkip' /= 0
            then Left $ TypeDecodingFailed
              "bitstring: unused bits without subsequent octets"
            else Right $ BitString $ toBitArray xs (fromIntegral toSkip')
          else Left $ TypeDecodingFailed
            (  "bitstring: skip number not within bound "
            ++ show toSkip'
            ++ " "
            ++  show s
            )

getCharacterString :: ASN1StringEncoding -> ByteString -> Either ASN1Error ASN1
getCharacterString encoding bs = Right $ ASN1String (ASN1CharacterString encoding bs)

getOctetString :: ByteString -> Either ASN1Error ASN1
getOctetString = Right . OctetString

getNull :: ByteString -> Either ASN1Error ASN1
getNull s
  | B.length s == 0 = Right Null
  | otherwise = Left $ TypeDecodingFailed "Null: data length not within bound"

-- | Return an OID.
getOID :: ByteString -> Either ASN1Error ASN1
getOID s
  | B.null s = Left $ TypeDecodingFailed "OID: no data"
  | otherwise = Right $ OID
      ( fromIntegral (x `div` 40)
      : fromIntegral (x `mod` 40)
      : arcs 1
      )
 where
  -- The first two arcs come from the first byte alone. Each further arc is
  -- a group of bytes with the top bit set, ended by one without it or by
  -- the end of the contents, of 7 bits each, most significant first.
  x = B.unsafeHead s
  n = B.length s
  arcs :: Int -> [Integer]
  arcs i
    | i >= n    = []
    | otherwise =
        let !e = groupEnd i
            !v | e - i < 8 = toInteger (small i e 0)
               | otherwise = naturalOfBytes (repack i e)
        in  v : arcs (e + 1)
  -- The last byte of the group starting at i.
  groupEnd :: Int -> Int
  groupEnd !j
    | testBit (B.unsafeIndex s j) 7 && j + 1 < n = groupEnd (j + 1)
    | otherwise = j
  -- At most eight groups of 7 bits: at most 56 bits.
  small :: Int -> Int -> Word64 -> Word64
  small !i !e !acc
    | i > e = acc
    | otherwise =
        small (i + 1) e ((acc `shiftL` 7) .|. fromIntegral (B.unsafeIndex s i .&. 0x7f))
  -- The 7-bit groups of bytes i to e, as big-endian bytes.
  repack :: Int -> Int -> ByteString
  repack i e =
    let !k = e - i + 1
        !m = (7 * k + 7) `div` 8
    in  BI.unsafeCreate m $ \p -> do
          let go !j !acc !nbits !pos
                | j < i = when (pos >= 0) $
                    -- The remaining bits, then zeros.
                    pokeByteOff p pos (fromIntegral acc :: Word8)
                      >> zeros (pos - 1)
                | otherwise = do
                    let acc' = acc .|. (fromIntegral (B.unsafeIndex s j .&. 0x7f) `shiftL` nbits)
                        nbits' = nbits + 7
                    if nbits' >= 8
                      then do
                        pokeByteOff p pos (fromIntegral acc' :: Word8)
                        go (j - 1) (acc' `shiftR` 8) (nbits' - 8) (pos - 1)
                      else go (j - 1) acc' nbits' pos
              zeros !pos = when (pos >= 0) $
                pokeByteOff p pos (0 :: Word8) >> zeros (pos - 1)
          go e (0 :: Word) (0 :: Int) (m - 1)

getTime :: ASN1TimeType -> ByteString -> Either ASN1Error ASN1
getTime timeType bs
  | Just t <- getCanonicalTime timeType bs = Right t
  | hasNonASCII bs = decodingError "contains non ASCII characters"
  | otherwise =
      case timeParseE format (BC.unpack bs) of -- BC.unpack is safe as we check ASCIIness first
        Left _  ->
          case timeParseE formatNoSeconds (BC.unpack bs) of
            Left _  -> decodingError ("cannot convert string " ++ BC.unpack bs)
            Right r -> parseRemaining r
        Right r -> parseRemaining r
 where
  parseRemaining r =
    case parseTimezone $ parseMs $ first adjustUTC r of
      Left err        -> decodingError err
      Right (dt', tz) -> Right $ ASN1Time timeType dt' tz

  adjustUTC dt@(DateTime (Date y m d) tod)
    | timeType == TimeGeneralized = dt
    -- RFC 5280 4.1.2.5.1: YY >= 50 is 19YY
    | y >= 2050 = DateTime (Date (y - 100) m d) tod
    | otherwise = dt
  formatNoSeconds = init format
  format
    | timeType == TimeGeneralized = 'Y':'Y':baseFormat
    | otherwise                   = baseFormat
  baseFormat = "YYMMDDHMIS"

  parseMs (dt, s) =
    case s of
      '.':s' -> let (ns, r) = first toNano $ spanToLength 3 isDigit s'
                 in (dt { dtTime = (dtTime dt) { todNSec = ns } }, r)
      _      -> (dt, s)
  parseTimezone (dt, s) =
    case s of
      '+':s' -> Right (dt, parseTimezoneFormat id s')
      '-':s' -> Right (dt, parseTimezoneFormat ((-1) *) s')
      ['Z'] -> Right (dt, Just timezone_UTC)
      ""     -> Right (dt, Nothing)
      _      -> Left ("unknown timezone format: " ++ s)

  parseTimezoneFormat transform s
      | length s == 4  = Just $ toTz $ toInt $ fst $ spanToLength 4 isDigit s
      | otherwise      = Nothing
   where
    toTz z = let (h,m) = z `divMod` 100
             in  TimezoneOffset $ transform (h * 60 + m)

  toNano :: String -> NanoSeconds
  toNano l = fromIntegral (toInt l * order * 1000000)
   where
    len   = length l
    order = case len of
              1 -> 100
              2 -> 10
              3 -> 1
              _ -> 1

  spanToLength :: Int -> (Char -> Bool) -> String -> (String, String)
  spanToLength len p = loop 0
   where
    loop i z
      | i >= len  = ([], z)
      | otherwise = case z of
          []   -> ([], [])
          x:xs -> if p x
                    then let (r1, r2) = loop (i + 1) xs
                         in  (x:r1, r2)
                    else ([], z)

  toInt :: String -> Int
  toInt = foldl (\acc w -> acc * 10 + (ord w - ord '0')) 0

  decodingError reason = Left $ TypeDecodingFailed
    ("time format invalid for " ++ show timeType ++ " : " ++ reason)
  hasNonASCII = isJust . B.find (> 0x7f)

-- FIXME need msec printed
-- | The forms of time that DER requires, YYMMDDHHMMSSZ (UTCTime) and
-- YYYYMMDDHHMMSSZ (GeneralizedTime), read directly. The result is what
-- 'getTime' gives for them by way of time-hourglass's 'timeParseE', which
-- does not check the range of any field: a month of 00 is December and of
-- 13 is January, and a UTCTime year YY is 19YY from 50 and 20YY below.
-- Anything else is Nothing.
getCanonicalTime :: ASN1TimeType -> ByteString -> Maybe ASN1
getCanonicalTime timeType bs
  | B.length bs /= len || B.unsafeIndex bs (len - 1) /= 0x5a = Nothing
  | not (allDigits 0) = Nothing
  | otherwise = Just $ ASN1Time timeType
      (DateTime (Date year month (two (o + 4)))
                (TimeOfDay (fromIntegral (two (o + 6))) (fromIntegral (two (o + 8)))
                           (fromIntegral (two (o + 10))) 0))
      (Just timezone_UTC)
 where
  -- The length, and the number of year digits beyond two.
  (len, o) = case timeType of
    TimeUTC         -> (13, 0)
    TimeGeneralized -> (15, 2)
  allDigits !i
    | i >= len - 1 = True
    | otherwise = let w = B.unsafeIndex bs i in w >= 0x30 && w <= 0x39 && allDigits (i + 1)
  digit i = fromIntegral (B.unsafeIndex bs i - 0x30) :: Int
  two i = 10 * digit i + digit (i + 1)
  year = case timeType of
    TimeUTC -> let yy = two 0 in if yy < 50 then 2000 + yy else 1900 + yy
    TimeGeneralized -> 100 * two 0 + two 2
  month = toEnum ((two (o + 2) - 1) `mod` 12)

putTime :: ASN1TimeType -> DateTime -> Maybe TimezoneOffset -> ByteString
putTime ty dt mtz
  | Just bs <- putCanonicalTime ty dt mtz = bs
  | otherwise = BC.pack etime
 where
  etime
    | ty == TimeUTC = timePrint "YYMMDDHMIS" dt ++ tzStr
    | otherwise     = timePrint "YYYYMMDDHMIS" dt ++ msecStr ++ tzStr
  msecStr = []
  tzStr = case mtz of
    Nothing                      -> ""
    Just tz
      | tz == timezone_UTC -> "Z"
      | otherwise          -> show tz

-- | The bytes of 'putTime' for a date that exists, a time of day within
-- range, and no time zone or UTC, written directly. time-hourglass's
-- 'timePrint' gives the same bytes for these; for other dates it may first
-- normalise the date, depending on whether a rewrite rule fires, so they are
-- left to it.
putCanonicalTime ::
     ASN1TimeType
  -> DateTime
  -> Maybe TimezoneOffset
  -> Maybe ByteString
putCanonicalTime ty (DateTime (Date y mon d) (TimeOfDay h mi sec ns)) mtz
  | not validZone = Nothing
  | y < minYear || y > 9999 = Nothing
  | d < 1 || d > daysInMonth = Nothing
  | h < 0 || h > 23 || mi < 0 || mi > 59 || sec < 0 || sec > 59 = Nothing
  | ns < 0 || ns >= 1000000000 = Nothing
  | otherwise = Just $ BI.unsafeCreate (yearLen + 10 + zoneLen) $ \p -> do
      case ty of
        TimeUTC -> two p 0 (y `mod` 100)
        TimeGeneralized -> two p 0 (y `div` 100) >> two p 2 (y `mod` 100)
      two p yearLen (m + 1)
      two p (yearLen + 2) d
      two p (yearLen + 4) (fromIntegral h)
      two p (yearLen + 6) (fromIntegral mi)
      two p (yearLen + 8) (fromIntegral sec)
      when (zoneLen == 1) $ pokeByteOff p (yearLen + 10) (0x5a :: Word8)
 where
  m = fromEnum mon
  (minYear, yearLen) = case ty of
    TimeUTC         -> (1900, 2)
    TimeGeneralized -> (1000, 4)
  (validZone, zoneLen) = case mtz of
    Nothing -> (True, 0)
    Just tz | tz == timezone_UTC -> (True, 1)
            | otherwise          -> (False, 0)
  leap = (y `mod` 4 == 0 && y `mod` 100 /= 0) || y `mod` 400 == 0
  daysInMonth = case m of
    1 -> if leap then 29 else 28
    _ | m `elem` [3, 5, 8, 10] -> 30
      | otherwise -> 31
  two :: Ptr Word8 -> Int -> Int -> IO ()
  two p o v = do
    pokeByteOff p o (fromIntegral (0x30 + v `div` 10) :: Word8)
    pokeByteOff p (o + 1) (fromIntegral (0x30 + v `mod` 10) :: Word8)

putInteger :: Integer -> ByteString
putInteger = bytesOfInteger

putBitString :: BitArray -> ByteString
putBitString (BitArray n bits) =
  B.concat [B.singleton (fromIntegral i), bits]
 where
  i = (8 - (n `mod` 8)) .&. 0x7

putString :: ByteString -> ByteString
putString l = l

{- no enforce check that oid1 is between [0..2] and oid2 is between [0..39] -}
putOID :: [Integer] -> ByteString
putOID oids = case oids of
  (oid1:oid2:suboids) ->
    -- The first byte is the low byte of oid1 * 40 + oid2. Each further arc
    -- is its 7-bit groups, most significant first, with the top bit set on
    -- all but the last; zero is one byte and a negative arc nothing.
    let eoidclass = fromIntegral (oid1 * 40 + oid2) :: Word8
        arcs = map arc suboids
        total = L.foldl' (\acc a -> acc + arcSize a) 1 arcs
    in  BI.unsafeCreate total $ \p -> do
          pokeByteOff p 0 eoidclass
          writeArcs (p `plusPtr` 1) arcs
  _ -> error ("invalid OID format " ++ show oids)
 where
  arc :: Integer -> Arc
  arc x
    | x == 0 = ArcSmall 0 1
    | x < 0 = ArcNone
    | x < bit 63 =
        let w = fromInteger x :: Word64
        in  ArcSmall w ((64 - countLeadingZeros w + 6) `div` 7)
    | otherwise =
        let mb = magnitudeBytes x
            bits = 8 * B.length mb - countLeadingZeros (B.unsafeHead mb)
        in  ArcBig mb ((bits + 6) `div` 7)

data Arc
  = ArcNone
  | ArcSmall !Word64 !Int      -- ^ The value and its number of groups.
  | ArcBig !ByteString !Int    -- ^ The big-endian bytes and the number of groups.

arcSize :: Arc -> Int
arcSize ArcNone        = 0
arcSize (ArcSmall _ g) = g
arcSize (ArcBig _ g)   = g

writeArcs :: Ptr Word8 -> [Arc] -> IO ()
writeArcs _ [] = pure ()
writeArcs p (a : as) = do
  writeArc p a
  writeArcs (p `plusPtr` arcSize a) as

-- | Write the groups of an arc, the last one at offset g - 1.
writeArc :: Ptr Word8 -> Arc -> IO ()
writeArc _ ArcNone = pure ()
writeArc p (ArcSmall w g) =
  forM_ [0 .. g - 1] $ \k ->
    pokeByteOff p k (group k g (fromIntegral (w `shiftR` (7 * (g - 1 - k)))))
writeArc p (ArcBig mb g) = go (B.length mb - 1) (0 :: Word) (0 :: Int) (g - 1)
 where
  go !j !acc !nbits !pos
    | pos < 0 = pure ()
    | nbits >= 7 = do
        pokeByteOff p pos (group pos g (fromIntegral acc))
        go j (acc `shiftR` 7) (nbits - 7) (pos - 1)
    | j < 0 = pokeByteOff p pos (group pos g (fromIntegral acc))
    | otherwise =
        go (j - 1) (acc .|. (fromIntegral (B.unsafeIndex mb j) `shiftL` nbits))
           (nbits + 8) pos

-- | The group at offset k of g: its low 7 bits, with the top bit set unless
-- it is the last.
group :: Int -> Int -> Word8 -> Word8
group k g w = (w .&. 0x7f) .|. (if k == g - 1 then 0 else 0x80)
{-# INLINE group #-}

putDouble :: Double -> ByteString
putDouble d
  | d == 0 = B.pack []
  | d == (1/0) = B.pack [0x40]
  | d == negate (1/0) = B.pack [0x41]
  | isNaN d = B.pack [0x42]
  | otherwise = B.cons (header .|. (expLen - 1)) -- encode length of exponent
                (expBS <> manBS)
 where
  (mkUnsigned, header)
    | d < 0     = (negate, bINARY_NEGATIVE_NUMBER_ID)
    | otherwise = (id, bINARY_POSITIVE_NUMBER_ID)
  (man, exp) = decodeFloat d
  (mantissa, exponent) = normalize (fromIntegral $ mkUnsigned man, exp)
  expBS = putInteger (fromIntegral exponent)
  expLen = fromIntegral (B.length expBS)
  manBS = putInteger (fromIntegral mantissa)

-- | Normalize the mantissa and adjust the exponent.
--
-- DER requires the mantissa to either be 0 or odd, so we right-shift it
-- until the LSB is 1, and then add the shift amount to the exponent.
--
-- TODO: handle denormal numbers
normalize :: (Word64, Int) -> (Word64, Int)
normalize (mantissa, exponent) = (mantissa `shiftR` sh, exponent + sh)
 where
  sh = countTrailingZeros mantissa

bINARY_POSITIVE_NUMBER_ID, bINARY_NEGATIVE_NUMBER_ID :: Word8
bINARY_POSITIVE_NUMBER_ID = 0x80
bINARY_NEGATIVE_NUMBER_ID = 0xc0
