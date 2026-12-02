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
import           Data.ASN1.BinaryEncoding.Writer ( toLazyByteString )
import           Data.ASN1.Encoding
                   ( ASN1Decoding (..), ASN1DecodingRepr (..), ASN1Encoding (..)
                   )
import           Data.ASN1.Error ( ASN1Error (..) )
import           Data.ASN1.Prim ( encodeConstructed, encodePrimitive )
import           Data.ASN1.Types ( ASN1 (..), ASN1ConstructionType (..) )
import           Data.ASN1.Types.Lowlevel
                   ( ASN1Event, ASN1Header (..), ASN1Length (..) )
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
  encodeASN1 _ l = toLazyByteString $ encodeToRaw l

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
    | otherwise = if i >= 2^((n-1)*8) && i < 2^(n*8)
        then Nothing
        else Just $ PolicyFailed "DER" "long length is not shortest"

encodeToRaw :: [ASN1] -> [ASN1Event]
encodeToRaw = concatMap writeTree . mkTree
 where
  writeTree (p@(Start _),children) = snd $ encodeConstructed p children
  writeTree (p,_)                  = snd $ encodePrimitive p

  mkTree [] = []
  mkTree (x@(Start _):xs) =
    let (tree, r) = spanEnd 0 xs
    in  (x, tree):mkTree r
  mkTree (p:xs) = (p, []) : mkTree xs

  spanEnd :: Int -> [ASN1] -> ([ASN1], [ASN1])
  spanEnd _ []             = ([], [])
  spanEnd 0 (x@(End _):xs) = ([x], xs)
  spanEnd lvl (x:xs)       = case x of
    Start _ -> let (ys, zs) = spanEnd (lvl+1) xs in (x:ys, zs)
    End _   -> let (ys, zs) = spanEnd (lvl-1) xs in (x:ys, zs)
    _       -> let (ys, zs) = spanEnd lvl xs in (x:ys, zs)
