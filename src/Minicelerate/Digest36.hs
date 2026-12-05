module Minicelerate.Digest36 (
    digest36,
) where

import Data.Bits       (unsafeShiftL, (.|.))
import Data.Char       (chr, ord)
import Data.Foldable   (foldl')
import Data.Word       (Word8)
import Numeric.Natural (Natural)

import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString    as BS

digest36 :: BS.ByteString -> String
digest36 contents =
    map to32 word32s
  where
    word8s :: [Word8]
    word8s = BS.unpack (SHA256.hash contents)

    integer :: Natural
    integer = foldl' (\x y -> unsafeShiftL x 8 .|. fromIntegral y) 0 word8s

    word32s :: [Natural]
    word32s = convertBase 32 integer

to32 :: Natural -> Char
to32 n
    | n < 10    = chr (ord '0' + fromIntegral n)
    | n < 36    = chr (ord 'a' + fromIntegral n - 10)
    | otherwise = '_'

convertBase :: Int -> Natural -> [Natural]
convertBase base0 i = dropWhile (<=0) $ go (fromIntegral base0) i where
    go :: Natural -> Natural -> [Natural]
    go p n
        | p2 > n =
            let (q, r) = quotRem n p
            in [q, r]

        | otherwise = concat
            [ [q, r]
            | m <- go p2 n
            , let (q, r) = quotRem m p
            ]

      where
        p2 = p * p
