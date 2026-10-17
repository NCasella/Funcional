module Elf.Parser.Overlay (detectOverlay) where

import qualified Data.ByteString as BS
import Data.Word (Word16)

import Elf.Parser.Internal (headerSize, phEntrySize, shEntrySize, sliceAt)
import Elf.Types

segmentEnd :: ProgramHeader -> Integer
segmentEnd ph = toInteger (phOffset ph) + toInteger (phFileSz ph)

sectionEnd :: SectionHeader -> Integer
sectionEnd sh
  | shType sh == SHT_NOBITS = 0
  | otherwise = toInteger (shOffset sh) + toInteger (shSize sh)

tableEnd :: Offset -> Word16 -> Int -> Integer
tableEnd offset count entrySize
  | count == 0 = 0
  | otherwise = toInteger offset + toInteger count * toInteger entrySize

mappedEnd :: ElfHeader -> [ProgramHeader] -> [SectionHeader] -> Integer
mappedEnd hdr phs shs =
  maximum (toInteger headerSize : tableEnds <> map segmentEnd phs <> map sectionEnd shs)
  where
    tableEnds =
      [ tableEnd (ehPhOff hdr) (ehPhNum hdr) phEntrySize
      , tableEnd (ehShOff hdr) (ehShNum hdr) shEntrySize
      ]

detectOverlay :: ElfHeader -> [ProgramHeader] -> [SectionHeader] -> BS.ByteString -> Maybe OverlayInfo
detectOverlay hdr phs shs bytes
  | overlaySize_ <= 0 = Nothing
  | otherwise = Just OverlayInfo{
      overlayOffset   = fromIntegral end,
      overlaySize     = fromIntegral overlaySize_,
      overlayContents = sliceAt bytes (fromIntegral end) (fromIntegral overlaySize_)
      }
  where
    end          = mappedEnd hdr phs shs
    overlaySize_ = toInteger (BS.length bytes) - end
