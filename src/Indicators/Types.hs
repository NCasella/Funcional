module Indicators.Types ( Indicator (..), IndicatorKind (..), SegmentInfo (..) ) where

import Data.Text (Text)
import Data.Word (Word64)

import Elf.Types

data Indicator = Indicator Locus IndicatorKind deriving (Eq, Ord, Show)

data IndicatorKind = SegmentWX SegmentInfo | EntryNotInExecLoad Addr | RunPath Text | SectionEntropy SectionName Double | Overlay OverlayInfo
  deriving (Eq, Ord, Show)

data SegmentInfo = SegmentInfo {
  segmentVirtualAddress:: Addr,
  segmentMemorySize:: Word64
  } deriving (Eq, Ord, Show)
