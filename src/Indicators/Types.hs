module Indicators.Types ( Indicator (..), IndicatorKind (..), SegmentInfo (..),
  MismatchDetail (..) ) where

import Data.Text (Text)
import Data.Word (Word64)

import Elf.Types

data Indicator = Indicator Locus IndicatorKind deriving (Eq, Ord, Show)

data IndicatorKind = SegmentWX SegmentInfo | EntryNotInExecLoad Addr
  | SectionSegmentMismatch [MismatchDetail] | InitArrayTargetOutsideExec Addr | RunPath Text
  | SectionEntropy SectionName Double | KnownSectionName Text | TextRelocations
  | SectionHeadersStripped | NoSymbolTable | Overlay OverlayInfo | InterpPath (Maybe Text)
  deriving (Eq, Ord, Show)

data SegmentInfo = SegmentInfo {
  segmentVirtualAddress :: Addr,
  segmentMemorySize     :: Word64
  } deriving (Eq, Ord, Show)

data MismatchDetail = AllocSectionOutsideLoad Int | ExecSectionInNonExecSegment Int Int
  deriving (Eq, Ord, Show)
