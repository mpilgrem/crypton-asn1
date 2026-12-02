{-# LANGUAGE BangPatterns #-}

{- |
Module      : Data.ASN1.BinaryEncoding.Encode
License     : BSD-style
Stability   : experimental
Portability : unknown

DER encoding of a list of values into one buffer: the values are grouped
into constructions, the size of each construction is worked out from the
sizes of its contents, and everything is then written in place.

The bytes are those of building the list of events with
'Data.ASN1.Prim.encodeConstructed' and 'Data.ASN1.Prim.encodePrimitive' and
writing them out: values are grouped the same way (a construction left open
at the end of the list is closed there, and an 'End' outside any
construction is an error), and each value has the same header and contents.
-}

module Data.ASN1.BinaryEncoding.Encode
  ( encodeDER
  ) where

import           Data.ASN1.Prim
                   ( encodeHeader, encodePrimitive, mkSmallestLength )
import           Data.ASN1.Serialize ( headerSize, pokeHeader )
import           Data.ASN1.Types ( ASN1 (..) )
import           Data.ASN1.Types.Lowlevel ( ASN1Event (..), ASN1Header )
import           Data.ByteString ( ByteString )
import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import qualified Data.ByteString.Unsafe as B
import           Foreign.Marshal.Utils ( copyBytes )
import           Foreign.Ptr ( Ptr, castPtr, plusPtr )
import           Data.Word ( Word8 )

-- | A value with its header, and the size of all of it.
data Tree
  = Leaf !Int !ASN1Header !ByteString
  | Node !Int !ASN1Header [Tree]

treeSize :: Tree -> Int
treeSize (Leaf n _ _) = n
treeSize (Node n _ _) = n

-- | Encode a list of values with the Distinguished Encoding Rules.
encodeDER :: [ASN1] -> ByteString
encodeDER values =
  let (trees, total) = topLevel values
  in  BI.unsafeCreate total $ \p -> writeTrees p trees

-- | Group the top level of the list: an 'End' here is encoded as a primitive,
-- which fails.
topLevel :: [ASN1] -> ([Tree], Int)
topLevel = go [] 0
 where
  go acc !n [] = (reverse acc, n)
  go acc !n (x@(Start _) : xs) =
    let (children, size, rest) = contents xs
        t = node x children size
    in  go (t : acc) (n + treeSize t) rest
  go acc !n (x : xs) = let t = leaf x in go (t : acc) (n + treeSize t) xs

-- | The contents of a construction, up to the 'End' that closes it or the
-- end of the list, with their total size and what follows.
contents :: [ASN1] -> ([Tree], Int, [ASN1])
contents = go [] 0
 where
  go acc !n [] = (reverse acc, n, [])
  go acc !n (End _ : xs) = (reverse acc, n, xs)
  go acc !n (x@(Start _) : xs) =
    let (children, size, rest) = contents xs
        t = node x children size
    in  go (t : acc) (n + treeSize t) rest
  go acc !n (x : xs) = let t = leaf x in go (t : acc) (n + treeSize t) xs

node :: ASN1 -> [Tree] -> Int -> Tree
node start children size =
  let hdr = encodeHeader True (mkSmallestLength size) start
  in  Node (headerSize hdr + size) hdr children

leaf :: ASN1 -> Tree
leaf v = case encodePrimitive v of
  (_, [Header hdr, Primitive b]) ->
    -- The header first: it is what fails for a value that is not a
    -- primitive.
    hdr `seq` Leaf (headerSize hdr + B.length b) hdr b
  _ -> error "Data.ASN1.BinaryEncoding.Encode: unexpected primitive encoding"

writeTrees :: Ptr Word8 -> [Tree] -> IO ()
writeTrees _ [] = pure ()
writeTrees p (t : ts) = do
  writeTree p t
  writeTrees (p `plusPtr` treeSize t) ts

writeTree :: Ptr Word8 -> Tree -> IO ()
writeTree p (Leaf _ hdr b) = do
  pokeHeader p hdr
  let h = headerSize hdr
  B.unsafeUseAsCStringLen b $ \(src, len) ->
    copyBytes (p `plusPtr` h) (castPtr src) len
writeTree p (Node _ hdr children) = do
  pokeHeader p hdr
  writeTrees (p `plusPtr` headerSize hdr) children
