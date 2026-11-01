{-# LANGUAGE OverloadedStrings #-}

module Report (renderReport, annotationsAt) where

import Data.Text (Text)
import qualified Data.Text as T

import Elf.Dump (dumpTables, renderTables)
import Elf.Types
import Indicators.Types

renderReport :: ElfFile -> [Indicator] -> Text
renderReport elf indicators = renderTables (annotationsAt indicators) (dumpTables elf)

annotationsAt :: [Indicator] -> Locus -> [Text]
annotationsAt indicators locus = [ describeIndicator kind | Indicator indicatorLocus kind <- indicators, indicatorLocus == locus ]

describeIndicator :: IndicatorKind -> Text
describeIndicator = T.pack . show
