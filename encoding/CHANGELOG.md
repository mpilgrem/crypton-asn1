Change log for `crypton-asn1-encoding`

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to the
[Haskell Package Versioning Policy](https://pvp.haskell.org/).

## UNRELEASED

* Add the rules-specific modules `Data.ASN1.Encoding.DER` and
  `Data.ASN1.Encoding.BER` alongside the existing generic API. DER provides
  decoding and encoding; BER provides decoding only. Both include strict and
  lazy decoding with representation-preserving alternatives.
* Module `Data.ASN1.Encoding` uses more expressive type variables in signatures,
  allowing better error messages.
* Faster decoding and encoding, with unchanged results. Decoding reads the
  input in one strict pass rather than splitting it into events and pairing
  them; INTEGERs are converted in linear time with `ghc-bignum` (GHC >= 9.0);
  OIDs and the DER forms of UTCTime and GeneralizedTime are read directly;
  `encodeASN1 DER`, `putHeader` and `toByteString` write into one buffer.
  Decoding a typical X.509 certificate is about six times faster, with a
  quarter of the allocation. With GHC >= 9.0 the package depends on
  `ghc-bignum`.
* Decoding and encoding a long OID arc takes time linear in its length,
  rather than quadratic.
* `parseBS` and `parseLBS` of `Data.ASN1.BinaryEncoding.Raw` split the input
  into events in one strict pass, with unchanged results, in time linear in
  the nesting depth rather than quadratic. The incremental `runParseState` is
  unchanged.
* `Data.ASN1.Prim` exports `encodePrimitiveData`, the contents octets of a
  primitive value.

## 0.11.0 - 2026-11-19

* `decodeASN1'` and the other decoding functions return a malformed value as
  `Left`, rather than throwing an exception when the result is evaluated.
* `getBitString` yields type decoding failed, as `Left`, if the `ByteString` is
  empty, rather than throwing an exception.
* `getBitString` now yields type decoding failed, as `Left`, if unused bits in
  the final subsequent octet are specified but there are no subsequent octets.

## 0.10.0 - 2025-08-01

* Depend on package `time-hourglass`, rather than `hourglass`. The fields of
  the `ASNTime` data constructor of data type `ASN1` are now types provided by
  the former package.
* Drop module `Data.ASN1.Object`, deprecated since `asn1-encoding-0.8.0`. Use
  module `Data.ASN1.Types`.
* Reexport module `Data.ASN1.Types` from package `crypton-asn1-types`.
* Drop unused dependency on `mtl` by test suite.

## 0.9.7 - 2025-07-20

* Move library modules to directory `src`.
* Drop support for GHC < 8.8.
* Use `LANAGUAGE RankNTypes`, rather than `LANGUAGE Rank2Types`.
* Use the `other-extensions` field in the Cabal file.
* Module `Data.ASN1.Stream` spun out to dependency package
  `crypton-asn1-types-0.3.6`.

## 0.9.6 - 2025-07-13

* Rename `asn1-encoding-0.9.6` package as `crypton-asn1-encoding-0.9.6`.
* Depend on `crypton-asn1-types`, rather than `asn1-types`.
* Change maintainer field to `Mike Pilgrem <public@pilgrem.com>` and
  `Kazu Yamamoto <kazu@iij.ad.jp>`.
* Add `CHANGELOG.md`.
* Cabal file specifies `cabal-version: 1.18` (not `>= 1.10`).
