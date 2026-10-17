{-# LANGUAGE OverloadedStrings #-}

module Elf.Parser.Strings (extractStrings) where

import qualified Data.ByteString as BS
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8')
import Data.Word (Word8)

import Elf.Parser.Internal (shnUndef)
import Elf.Types

minStringLength :: Int
minStringLength = 4

isPrintable :: Word8 -> Bool
isPrintable byte = byte >= 0x20 && byte <= 0x7e

decodeAll :: [BS.ByteString] -> [Text]
decodeAll = mapMaybe (either (const Nothing) Just . decodeUtf8')

stringTableEntries :: BS.ByteString -> [Text]
stringTableEntries bytes = decodeAll (filter (not . BS.null) (BS.split 0 bytes))

printableRuns :: BS.ByteString -> [Text]
printableRuns bytes = decodeAll (filter ((>= minStringLength) . BS.length) (BS.splitWith (not . isPrintable) bytes))

nameTableIndex :: ElfHeader -> Maybe Int
nameTableIndex hdr =
  if ehShStrNdx hdr == shnUndef then Nothing else Just (fromIntegral (ehShStrNdx hdr))

isReferencedStringTable :: Maybe Int -> Int -> SectionHeader -> Bool
isReferencedStringTable nameTableIdx sectionIdx sectionHeader =
  shType sectionHeader == SHT_STRTAB && nameTableIdx /= Just sectionIdx

sectionStrings :: Maybe Int -> (Int, SectionHeader) -> [(Locus, Text)]
sectionStrings nameTable (idx, sh)
  | isReferencedStringTable nameTable idx sh = at (stringTableEntries (shContents sh))
  | shName sh == ".rodata" = at (printableRuns (shContents sh))
  | otherwise = []
  where
    at = map (\text -> (AtSection idx, text))

overlayStrings :: Maybe OverlayInfo -> [(Locus, Text)]
overlayStrings = maybe [] (map (\text -> (AtOverlay, text)) . printableRuns . overlayContents)

extractStrings :: ElfHeader -> [SectionHeader] -> Maybe OverlayInfo -> [(Locus, Text)]
extractStrings hdr sections overlayInfo =
  concatMap (sectionStrings (nameTableIndex hdr)) (zip [0 ..] sections) <> overlayStrings overlayInfo
