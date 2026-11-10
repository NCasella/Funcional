{-# LANGUAGE OverloadedStrings #-}
module Elf.Dump (Row (..), Table (..), dumpTables, renderTables) where

import Data.Maybe (maybeToList)
import Data.Text (Text)
import qualified Data.Text as T
import Numeric (showHex)

import Elf.Types

data Row = Row { rowLocus :: Maybe Locus, rowText :: Text } deriving (Eq, Show)

data Table = Table { tableTitle :: Text, tableRows :: [Row] } deriving (Eq, Show)

dumpTables :: ElfFile -> [Table]
dumpTables elf =
  [ headerTable (elfHeader elf), 
  Table { tableTitle = "Program Headers", tableRows = (zipWith segmentRow [0 .. ] (progHeaders elf)) }, 
  Table { tableTitle = "Section Headers", tableRows = (zipWith sectionRow [0 .. ] (sectHeaders elf)) }, 
  Table { tableTitle = "Dynamic", tableRows = (zipWith dynamicRow [0 .. ] (dynEntries elf)) },
  Table { tableTitle = "Overlay", tableRows = map overlayRow (maybeToList (overlay elf)) }
  ]

headerTable :: ElfHeader -> Table
headerTable hdr = Table { tableTitle = "ELF Header", tableRows = [Row
   {rowLocus = Nothing,  rowText = (keyValue "Type" (tshow (ehType hdr)))},
 Row {rowLocus = Nothing,rowText = (keyValue "Machine" (hex (ehMachine hdr)))},
 Row {rowLocus = (Just AtHeader),  rowText = (keyValue "Entry point" (hex (ehEntry hdr)))},
 Row {rowLocus = Nothing,  rowText = (keyValue
                 "Program headers" (tableLocation (ehPhNum hdr) (ehPhOff hdr)))},
 Row {rowLocus = Nothing,  rowText = (keyValue
                 "Section headers" (tableLocation (ehShNum hdr) (ehShOff hdr)))}] }
  where tableLocation count offset = tshow count <> " at offset " <> hex offset

segmentRow ::Int -> ProgramHeader -> Row
segmentRow index ph = Row (Just (AtSegment index)) $ indexed index
  [ keyValue "type"  (tshow (phType ph)), 
  keyValue "vaddr" (hex (phVAddr ph)), 
  keyValue "memsz" (hex (phMemSz ph)), 
  keyValue "flags" (segmentFlagLetters (phFlags ph))
  ]

sectionRow :: Int -> SectionHeader -> Row
sectionRow index sh = Row (Just (AtSection index)) $ indexed index
  [ keyValue "name"  (shName sh), 
  keyValue "type"  (tshow (shType sh)), 
  keyValue "flags" (sectionFlagLetters (shFlags sh))
  ]

dynamicRow:: Int -> DynamicEntry -> Row
dynamicRow index entry = Row (Just (AtDynEntry index)) $
  indexed index [keyValue (tshow (dynTag entry)) (renderDynamicValue (dynVal entry))]

renderDynamicValue :: DynamicValue -> Text
renderDynamicValue (DynNumber value)      = hex value
renderDynamicValue (DynString text)       = text
renderDynamicValue (DynUnresolved offset) = hex offset <> " (unresolved string)"

overlayRow :: OverlayInfo -> Row
overlayRow info = Row (Just AtOverlay) $
  T.intercalate ", " [keyValue "offset" (hex (overlayOffset info)), keyValue "size" (hex (overlaySize info))]

segmentFlagLetters ::SegmentFlags -> Text
segmentFlagLetters flags = flagLetters [(segReadable flags, 'R'), (segWritable flags, 'W'), (segExecutable flags, 'X')]

sectionFlagLetters ::SectionFlags -> Text
sectionFlagLetters flags = flagLetters [(shfWrite flags, 'W'), (shfAlloc flags, 'A'), (shfExecInstr flags, 'X')]

flagLetters ::[(Bool, Char)] -> Text
flagLetters = T.pack . map (\(isSet, letter) -> if isSet then letter else '-')

renderTables :: (Locus -> [Text]) -> [Table] -> Text
renderTables annotate = T.intercalate "\n" . map (renderTable annotate)

renderTable :: (Locus -> [Text]) -> Table -> Text
renderTable annotate (Table title rows) = T.unlines ((title <> ":") : map ("  " <>) body)
  where
    body | null rows = ["(none)"] | otherwise = map (renderRow annotate) rows

renderRow :: (Locus -> [Text]) -> Row -> Text
renderRow annotate row = rowText row <> foldMap ("  <- " <>) (foldMap annotate (rowLocus row))

indexed:: Int -> [Text] -> Text
indexed index pairs = "[" <> tshow index <> "] " <> T.intercalate ", " pairs

keyValue:: Text -> Text -> Text
keyValue key value = key <> ": " <> value

hex ::(Integral a, Show a) => a -> Text
hex value = "0x" <> T.pack (showHex value "")

tshow:: Show a => a -> Text
tshow = T.pack . show
