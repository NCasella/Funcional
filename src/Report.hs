{-# LANGUAGE OverloadedStrings #-}

module Report (renderReport, annotationsAt) where

import Data.Text (Text)
import qualified Data.Text as T
import Numeric (showHex)

import Elf.Dump (dumpTables, renderTables)
import Elf.Types
import Indicators.Types

renderReport :: ElfFile -> [Indicator] -> Text
renderReport elf indicators = renderTables (annotationsAt indicators) (dumpTables elf)

annotationsAt :: [Indicator] -> Locus -> [Text]
annotationsAt indicators locus = [ describeIndicator kind | Indicator indicatorLocus kind <- indicators, indicatorLocus == locus ]

describeIndicator :: IndicatorKind -> Text
describeIndicator (Overlay info) =
  "Overlay of " <> T.pack (show (overlaySize info)) <> " bytes at 0x" <> T.pack (showHex (overlayOffset info) "")
describeIndicator kind = T.pack (show kind)
