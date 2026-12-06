{- |
Module      : Data.ASN1.BinaryEncoding
License     : BSD-style
Copyright   : (c) 2010-2013 Vincent Hanquez <vincent@snarc.org>
Stability   : experimental
Portability : unknown

A module containing ASN.1 BER and DER specification encoding/decoding.
-}

module Data.ASN1.BinaryEncoding
  ( BER (..)
  , DER (..)
  ) where

import           Data.ASN1.BinaryEncoding.Decode ( decodeReprs, decodeValues )
import           Data.ASN1.BinaryEncoding.Encode ( encodeDER )
import           Data.ASN1.Encoding
                   ( ASN1Decoding (..), ASN1DecodingRepr (..), ASN1Encoding (..)
                   )
import           Data.ASN1.Error ( ASN1Error (..) )
import           Data.ASN1.Types.Lowlevel
                   ( ASN1Header (..), ASN1Length (..) )
import           Data.Bits ( shiftL )
import qualified Data.ByteString.Lazy as L

-- | Basic Encoding Rules (BER).
data BER = BER

-- | Distinguished Encoding Rules (DER).
data DER = DER

instance ASN1DecodingRepr BER where
  decodeASN1Repr _ = decodeReprs (const Nothing) . L.toStrict

instance ASN1Decoding BER where
  decodeASN1 _ = decodeValues (const Nothing) . L.toStrict

instance ASN1DecodingRepr DER where
  decodeASN1Repr _ = decodeReprs checkDER . L.toStrict

instance ASN1Decoding DER where
  decodeASN1 _ = decodeValues checkDER . L.toStrict

instance ASN1Encoding DER where
  encodeASN1 _ = L.fromStrict . encodeDER

-- | DER header need to be all of finite size and of minimum possible size.
checkDER :: ASN1Header -> Maybe ASN1Error
checkDER (ASN1Header _ _ _ len) = checkLength len
 where
  checkLength :: ASN1Length -> Maybe ASN1Error
  checkLength LenIndefinite =
    Just $ PolicyFailed "DER" "indefinite length not allowed"
  checkLength (LenShort _) = Nothing
  checkLength (LenLong n i)
    | n == 1 && i < 0x80  =
        Just $ PolicyFailed "DER" "long length should be a short length"
    | n == 1 && i >= 0x80 = Nothing
    | otherwise = if i >= pow256 (n - 1) && i < pow256 n
        then Nothing
        else Just $ PolicyFailed "DER" "long length is not shortest"
  -- 256 ^ k as an Int, wrapping as (^) does: 0 from k = 8.
  pow256 :: Int -> Int
  pow256 k = 1 `shiftL` (8 * k)
