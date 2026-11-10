module Indicators.Static (extractIndicators, extractSegmentWXIndicators,
  extractEntryNotInExecLoadIndicators, extractSectionEntropyIndicators, measureShannonEntropy,
  entropySizeFloor, extractOverlayIndicators, extractRunPathIndicators) where

import qualified Data.ByteString as BS

import Elf.Types ( Addr, ElfFile(elfHeader, progHeaders, sectHeaders, overlay, dynEntries), ElfHeader(..), ProgramHeader(..),SegmentFlags(..), Locus(..), SegmentType (PT_LOAD), SectionHeader(..), OverlayInfo, DynamicEntry(..),DynamicValue(..), DynamicTag(..))
import Indicators.Types
    ( Indicator(..),
      SegmentInfo(..),
      IndicatorKind(..) )
import Data.Maybe

extractIndicators :: ElfFile -> [Indicator]
extractIndicators elf =
  extractSegmentWXIndicators (progHeaders elf)
    <> extractEntryNotInExecLoadIndicators (elfHeader elf) (progHeaders elf)
    <> extractSectionEntropyIndicators (sectHeaders elf)
    <> extractOverlayIndicators (overlay elf)
    <> extractRunPathIndicators (dynEntries elf)

extractRunPathIndicators :: [DynamicEntry] -> [Indicator]
extractRunPathIndicators dynamicEntries =  mapMaybe buildMaybeRunPathIndicators (zip [0..] dynamicEntries) 

buildMaybeRunPathIndicators:: (Int ,DynamicEntry) -> Maybe Indicator
buildMaybeRunPathIndicators (i, DynamicEntry dTag (DynString text))= if dTag `elem` [DT_RPATH,DT_RUNPATH] 
  then Just(Indicator (AtDynEntry i) (RunPath text)) else Nothing
buildMaybeRunPathIndicators (_,_)=Nothing

extractOverlayIndicators :: Maybe OverlayInfo -> [Indicator]
extractOverlayIndicators maybeOverlay = foldMap (\info-> [Indicator AtOverlay (Overlay info)]) maybeOverlay

entropySizeFloor :: Int
entropySizeFloor = 256

extractSectionEntropyIndicators :: [SectionHeader] -> [Indicator]
extractSectionEntropyIndicators sectionHeaders =
  [ Indicator (AtSection sectionIndex) (SectionEntropy (shName sectionHeader) (measureShannonEntropy contents))
  | (sectionIndex, sectionHeader) <- zip [0 ..] sectionHeaders, 
  let contents = shContents sectionHeader, BS.length contents >= entropySizeFloor
  ]

measureShannonEntropy :: BS.ByteString -> Double
measureShannonEntropy bytes = -foldr(\p sigma ->p * logBase 2 p + sigma) 0 (computeByteProbabilities bytes)

computeByteProbabilities :: BS.ByteString -> [Double]
computeByteProbabilities bytes=map((/ total) . fromIntegral . BS.length) (BS.group (BS.sort bytes))
  where
    total = fromIntegral (BS.length bytes)

extractSegmentWXIndicators :: [ProgramHeader] -> [Indicator]
extractSegmentWXIndicators programHeaders = map buildSegmentWXIndicator writableExecutableLoadSegments
  where
    writableExecutableLoadSegments =
      filter (isWritableExecutableLoadSegment . snd) (zip [0 ..] programHeaders)

buildSegmentWXIndicator :: (Int, ProgramHeader) -> Indicator
buildSegmentWXIndicator (segmentIndex, programHeader) =
  Indicator (AtSegment segmentIndex) (SegmentWX SegmentInfo {
    segmentVirtualAddress = phVAddr programHeader,
    segmentMemorySize = phMemSz programHeader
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
    coversEntryPoint programHeader =isExecutableLoadSegment programHeader && containsAddress entryPoint programHeader

isExecutableLoadSegment :: ProgramHeader -> Bool
isExecutableLoadSegment programHeader =phType programHeader ==PT_LOAD && segExecutable (phFlags programHeader)

containsAddress :: Addr -> ProgramHeader -> Bool
containsAddress address programHeader =phVAddr programHeader <= address && address - phVAddr programHeader < phMemSz programHeader
