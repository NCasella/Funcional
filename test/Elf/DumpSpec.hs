{-# LANGUAGE OverloadedStrings #-}
module Elf.DumpSpec (tests) where

import qualified Data.ByteString as BS
import Data.List (find, findIndex, sort)
import Data.Maybe (isJust, mapMaybe)
import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))

import Elf.Dump (Row (..), Table (..), dumpTables, renderTables)
import Elf.Parser (parseElf)
import Elf.Types

fixtureBinary :: FilePath
fixtureBinary = "test/fixtures/baseline.out"

tests :: TestTree
tests = testGroup "Elf.Dump" [ dumpTablesTests, renderTablesTests ]

dumpTablesTests :: TestTree
dumpTablesTests = testGroup "dumpTables"
  [ testCase "emits the header, program header, section header, dynamic, symbol and overlay tables in order" $
      withFixtureElf $ \elf ->
        map tableTitle (dumpTables elf)
          @?= ["ELF Header", "Program Headers", "Section Headers", "Dynamic", "Dynamic Symbols", "Symbols", "Overlay"]

  , testCase "shows resolved library names in the dynamic table" $
      withFixtureElf $ \elf ->
        any (T.isInfixOf "libc.so.6" . rowContent) (tableRows (tableNamed "Dynamic" elf)) @?= True

  , testCase "tags the overlay row with the overlay locus" $
      withFixtureElf $ \elf ->
        map rowLocus (tableRows (tableNamed "Overlay" elf { overlay = Just appendedPayload })) @?= [Just AtOverlay]

  , testCase "emits an empty overlay table for a binary without an overlay" $
      withFixtureElf $ \elf -> tableRows (tableNamed "Overlay" elf { overlay = Nothing }) @?= []

  , testCase "tags only the entry point row of the header with a locus" $
      withFixtureElf $ \elf ->
        map rowLocus (filter (isJust . rowLocus) (tableRows (tableNamed "ELF Header" elf))) @?= [Just AtHeader]

  , testCase "tags every program header row with its program header index" $
      withFixtureElf $ \elf ->
        map rowLocus (tableRows (tableNamed "Program Headers" elf))
          @?= map (Just . AtSegment) [0 .. length (progHeaders elf) - 1]

  , testCase "tags every section row with its section header index" $
      withFixtureElf $ \elf ->
        map rowLocus (tableRows (tableNamed "Section Headers" elf))
          @?= map (Just . AtSection) [0 .. length (sectHeaders elf) - 1]

  , testCase "tags every dynamic row with its dynamic entry index" $
      withFixtureElf $ \elf ->
        map rowLocus (tableRows (tableNamed "Dynamic" elf))
          @?= map (Just . AtDynEntry) [0 .. length (dynEntries elf) - 1]

  , testCase "emits an empty section table for a binary without section headers" $
      withFixtureElf $ \elf -> tableRows (tableNamed "Section Headers" elf { sectHeaders = [] }) @?= []
  , headerTests, segmentAndSectionTests, symbolTableTests
  ]

headerTests :: TestTree
headerTests = testGroup "ELF Header table"
  [ testCase "shows the interpreter path" $
      withFixtureElf $ \elf -> any (T.isInfixOf "/lib64/ld-linux") (headerTexts elf) @?= True

  , testCase "keeps the interpreter row for a binary without PT_INTERP" $
      withFixtureElf $ \elf -> do
        let static = elf { progHeaders = filter ((/= PT_INTERP) . phType) (progHeaders elf) }
        length (headerTexts static) @?= length (headerTexts elf)
        any (T.isInfixOf "ld-linux") (headerTexts static) @?= False

  , testCase "stops the interpreter path at its NUL terminator" $
      withFixtureElf $ \elf ->
        any (T.isInfixOf "trailing") (headerTexts (withInterp "/lib/ld.so\0trailing" elf)) @?= False

  , testCase "renders non-printable interpreter bytes as printable ASCII" $
      withFixtureElf $ \elf ->
        all (T.all isPrintableAscii) (headerTexts (withInterp (BS.pack [0x2f, 0xff, 0x01, 0x78]) elf)) @?= True

  , testCase "names a known machine" $
      withFixtureElf $ \elf -> any (T.isInfixOf "x86-64") (headerTexts elf) @?= True

  , testCase "falls back to hex for an unknown machine" $
      withFixtureElf $ \elf ->
        any (T.isInfixOf "0x4242") (headerTexts elf { elfHeader = (elfHeader elf) { ehMachine = EM_OTHER 0x4242 } }) @?= True

  , testCase "shows the OS ABI" $
      withFixtureElf $ \elf ->
        headerTexts (withOsAbi ELFOSABI_SYSV elf) /= headerTexts (withOsAbi ELFOSABI_GNU elf) @?= True

  , testCase "falls back to hex for an unknown OS ABI" $
      withFixtureElf $ \elf -> any (T.isInfixOf "0x61") (headerTexts (withOsAbi (ELFOSABI_OTHER 0x61) elf)) @?= True
  ]

segmentAndSectionTests :: TestTree
segmentAndSectionTests = testGroup "segment and section rows"
  [ testCase "shows a segment's file offset, file size and alignment" $
      withFixtureElf $ \elf ->
        map (\row -> all (`T.isInfixOf` rowContent row) ["0x1a2b3", "0x2c3d4", "0x3e4f5"])
          (tableRows (tableNamed "Program Headers" elf { progHeaders = [probeSegment] }))
          @?= [True]

  , testCase "shows a section's address, file offset and size" $
      withFixtureElf $ \elf ->
        map (\row -> all (`T.isInfixOf` rowContent row) ["0x5a6b7", "0x6c7d8", "0x7e8f9"])
          (tableRows (tableNamed "Section Headers" elf { sectHeaders = [probeSection] }))
          @?= [True]
  ]

symbolTableTests :: TestTree
symbolTableTests = testGroup "symbol tables"
  [ testCase "lists every .dynsym entry, in order, in the dynamic symbol table" $
      withFixtureElf $ \elf ->
        rowsNameSymbols (tableRows (tableNamed "Dynamic Symbols" elf)) (filter symIsDynamic (symbols elf)) @?= True

  , testCase "lists every .symtab entry, in order, in the symbol table" $
      withFixtureElf $ \elf ->
        rowsNameSymbols (tableRows (tableNamed "Symbols" elf)) (filter (not . symIsDynamic) (symbols elf)) @?= True

  , testCase "tags no symbol row with a locus" $
      withFixtureElf $ \elf ->
        filter (isJust . rowLocus) (concatMap (tableRows . (`tableNamed` elf)) ["Dynamic Symbols", "Symbols"]) @?= []

  , testCase "marks an undefined symbol as an import" $
      withFixtureElf $ \elf ->
        fmap (T.isInfixOf "import") (symbolRowText "__libc_start_main" "Dynamic Symbols" elf) @?= Just True

  , testCase "does not mark the null symbol as an import" $
      withFixtureElf $ \elf ->
        fmap (T.isInfixOf "import" . rowContent) (take 1 (tableRows (tableNamed "Dynamic Symbols" elf))) @?= [False]

  , testCase "does not mark a defined symbol as an import" $
      withFixtureElf $ \elf ->
        fmap (T.isInfixOf "import") (symbolRowText "main" "Symbols" elf) @?= Just False

  , testCase "shows a defined symbol's value and size" $
      withFixtureElf $ \elf ->
        fmap (\text -> all (`T.isInfixOf` text) ["0x4d2c1", "0x5e7"]) (symbolRowText "probe" "Symbols" elf { symbols = [probeSymbol] })
          @?= Just True

  , testCase "emits empty symbol tables for a binary without symbols" $
      withFixtureElf $ \elf ->
        map (tableRows . (`tableNamed` elf { symbols = [] })) ["Dynamic Symbols", "Symbols"] @?= [[], []]
  ]

rowContent :: Row -> T.Text
rowContent = T.unwords . rowCells

headerTexts :: ElfFile -> [T.Text]
headerTexts = map rowContent . tableRows . tableNamed "ELF Header"

withOsAbi :: OSAbiIdentifier -> ElfFile -> ElfFile
withOsAbi abi elf = elf { elfHeader = (elfHeader elf) { ehOsAbi = abi } }

withInterp :: BS.ByteString -> ElfFile -> ElfFile
withInterp path elf = elf { progHeaders = map replacePath (progHeaders elf) }
  where
    replacePath ph
      | phType ph == PT_INTERP = ph { phContents = path, phFileSz = fromIntegral (BS.length path) }
      | otherwise = ph

isPrintableAscii :: Char -> Bool
isPrintableAscii c = c >= ' ' && c <= '~'

rowsNameSymbols :: [Row] -> [Symbol] -> Bool
rowsNameSymbols rows syms = length rows == length syms && and (zipWith (\row sym -> symName sym `T.isInfixOf` rowContent row) rows syms)

symbolRowText :: T.Text -> T.Text -> ElfFile -> Maybe T.Text
symbolRowText name title elf = rowContent . fst <$> find ((== name) . symName . snd) (zip (tableRows (tableNamed title elf)) tableSymbols)
  where
    tableSymbols = filter ((== (title == "Dynamic Symbols")) . symIsDynamic) (symbols elf)

probeSegment :: ProgramHeader
probeSegment = ProgramHeader
  { phType = PT_LOAD, phFlags = SegmentFlags True False False, phOffset = 0x1a2b3, phVAddr = 0x9000, phPAddr = 0x9000
  , phFileSz = 0x2c3d4, phMemSz = 0x2c3d4, phAlign = 0x3e4f5, phContents = BS.empty }

probeSection :: SectionHeader
probeSection = SectionHeader
  { shName = ".probe", shType = SHT_PROGBITS, shFlags = SectionFlags False True False, shAddr = 0x5a6b7
  , shOffset = 0x6c7d8, shSize = 0x7e8f9, shLink = 0, shInfo = 0, shAddralign = 1, shEntsize = 0, shContents = BS.empty }

probeSymbol :: Symbol
probeSymbol = Symbol
  { symName = "probe", symValue = 0x4d2c1, symSize = 0x5e7, symBind = STB_GLOBAL, symType = STT_OBJECT
  , symShndx = SHN_INDEX 3, symIsDynamic = False }

renderTablesTests :: TestTree
renderTablesTests = testGroup "renderTables"
  [ testCase "puts an annotation on the line of the row whose locus it names" $
      fmap (T.isInfixOf "SegmentWX") (lineContaining "load1" (renderTables (annotateOnly (AtSegment 1) ["SegmentWX"]) twoSegments))
        @?= Just True

  , testCase "leaves rows with other loci unannotated" $
      fmap (T.isInfixOf "SegmentWX") (lineContaining "load0" (renderTables (annotateOnly (AtSegment 1) ["SegmentWX"]) twoSegments))
        @?= Just False

  , testCase "puts every annotation of a row on that row's line" $
      fmap (\line -> all (`T.isInfixOf` line) ["first-note", "second-note"])
        (lineContaining "entry" (renderTables (annotateOnly AtHeader ["first-note", "second-note"]) [Table "ELF Header" [] [Row (Just AtHeader) ["entry"]]]))
        @?= Just True

  , testCase "never annotates a row without a locus" $
      T.isInfixOf "any-note" (renderTables (const ["any-note"]) [Table "ELF Header" [] [Row Nothing ["Type"]]]) @?= False

  , testCase "renders every row of every table" $
      length (rowPositions threeRowsInTwoTables) @?= 3

  , testCase "keeps tables and rows in their given order" $
      rowPositions threeRowsInTwoTables @?= sort (rowPositions threeRowsInTwoTables)

  , testCase "still shows a table's title when it has no rows" $
      T.isInfixOf "Section Headers" (renderTables noAnnotations [Table "Section Headers" [] []]) @?= True
  ]

appendedPayload :: OverlayInfo
appendedPayload = OverlayInfo { overlayOffset = 0x3700, overlaySize = 16, overlayContents = BS.replicate 16 0xaa }

twoSegments :: [Table]
twoSegments = [Table "Program Headers" [] [Row (Just (AtSegment 0)) ["load0"], Row (Just (AtSegment 1)) ["load1"]]]

threeRowsInTwoTables :: [Table]
threeRowsInTwoTables = [Table "A" [] [Row Nothing ["row-one"], Row Nothing ["row-two"]], Table "B" [] [Row Nothing ["row-three"]]]

rowPositions :: [Table] -> [Int]
rowPositions tables = mapMaybe (\text -> findIndex (T.isInfixOf text) renderedLines) ["row-one", "row-two", "row-three"]
  where
    renderedLines = T.lines (renderTables noAnnotations tables)

lineContaining :: T.Text -> T.Text -> Maybe T.Text
lineContaining needle = find (T.isInfixOf needle) . T.lines

noAnnotations :: Locus -> [T.Text]
noAnnotations = const []

annotateOnly :: Locus -> [T.Text] -> Locus -> [T.Text]
annotateOnly target annotations locus
  | locus == target = annotations
  | otherwise       = []

tableNamed :: T.Text -> ElfFile -> Table
tableNamed title elf = case filter ((== title) . tableTitle) (dumpTables elf) of
  table : _ -> table
  []        -> Table title [] []

withFixtureElf :: (ElfFile -> Assertion) -> Assertion
withFixtureElf check = do
  bytes <- BS.readFile fixtureBinary
  either (\err -> assertFailure ("expected Right, got Left " <> show err)) check (parseElf bytes)
