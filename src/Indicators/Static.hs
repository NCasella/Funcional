-- | ElfFile -> [Indicator], static data only, total over ElfFile.
-- Rung 3.
module Indicators.Static (extractIndicators, extractSegmentWXIndicators,
  extractEntryNotInExecLoadIndicators) where

import Elf.Types ( Addr, ElfFile(elfHeader, progHeaders), ElfHeader(..), ProgramHeader(..),SegmentFlags(..), Locus(..), SegmentType (PT_LOAD) )
import Indicators.Types
    ( Indicator(..),
      SegmentInfo(..),
      IndicatorKind(..) )

extractIndicators :: ElfFile -> [Indicator]
extractIndicators elf =
  extractSegmentWXIndicators (progHeaders elf)
    <> extractEntryNotInExecLoadIndicators (elfHeader elf) (progHeaders elf)

extractSegmentWXIndicators :: [ProgramHeader] -> [Indicator]
extractSegmentWXIndicators programHeaders = map buildSegmentWXIndicator writableExecutableLoadSegments
  where
    writableExecutableLoadSegments =
      filter (isWritableExecutableLoadSegment . snd) (zip [0 ..] programHeaders)

buildSegmentWXIndicator :: (Int, ProgramHeader) -> Indicator
buildSegmentWXIndicator (segmentIndex, programHeader) =
  Indicator (AtSegment segmentIndex) (SegmentWX SegmentInfo {
    segmentVirtualAddress = phVAddr programHeader,
    segmentMemorySize     = phMemSz programHeader
    })

isWritableExecutableLoadSegment :: ProgramHeader -> Bool
isWritableExecutableLoadSegment programHeader = isExecutableLoadSegment programHeader && segWritable (phFlags programHeader)

extractEntryNotInExecLoadIndicators :: ElfHeader -> [ProgramHeader] -> [Indicator]
extractEntryNotInExecLoadIndicators fileHeader programHeaders
  | entryPoint == 0 = []
  | any coversEntryPoint programHeaders = []
  | otherwise = [Indicator AtHeader (EntryNotInExecLoad entryPoint)]
  where
    entryPoint = ehEntry fileHeader
    coversEntryPoint programHeader =
      isExecutableLoadSegment programHeader && containsAddress entryPoint programHeader

isExecutableLoadSegment :: ProgramHeader -> Bool
isExecutableLoadSegment programHeader =
  phType programHeader == PT_LOAD && segExecutable (phFlags programHeader)

containsAddress :: Addr -> ProgramHeader -> Bool
containsAddress address programHeader =
  phVAddr programHeader <= address && address - phVAddr programHeader < phMemSz programHeader
