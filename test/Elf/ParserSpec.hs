{-# LANGUAGE OverloadedStrings #-}

module Elf.ParserSpec (tests) where

import Data.Binary.Put (putWord16le, putWord32le, putWord64le, putWord8, runPut)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as BSL
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (filterM)
import Data.Char (isSpace)
import Data.Foldable (traverse_)
import Data.List (find, partition, stripPrefix)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import qualified Data.Text as T
import Data.Word (Word16, Word32, Word64, Word8)
import Numeric (readHex)
import System.Directory (doesFileExist, listDirectory)
import System.Process (readProcess)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))

import Elf.Parser (ParserErr (..), detectOverlay, parseDynamicEntries, parseElf, parseHeader, parseProgramHeaders, parseSectionHeaders, parseSymbols)
import Elf.Types

realBinary :: FilePath
realBinary = "/bin/ls"

fixtureBinary :: FilePath
fixtureBinary = "test/fixtures/baseline.out"

tests :: TestTree
tests = testGroup "Elf.Parser"
  [ headerTests, programHeaderTests, sectionHeaderTests, dynamicEntryTests, dynamicStringTests, symbolTests
  , overlayTests, elfFileTests
  ]

headerTests :: TestTree
headerTests = testGroup "parseHeader"
  [ testCase "matches readelf's header fields for a real binary" $ do
      bytes <- BS.readFile realBinary
      ref <- readelfHeaderFields realBinary
      case parseHeader bytes of
        Left err -> assertFailure ("expected Right, got Left " <> show err)
        Right hdr -> do
          ehType hdr @?= refType ref
          ehEntry hdr @?= refEntry ref
          ehPhOff hdr @?= refPhOff ref
          ehShOff hdr @?= refShOff ref
          ehFlags hdr @?= refFlags ref
          ehPhNum hdr @?= refPhNum ref
          ehShNum hdr @?= refShNum ref
          ehShStrNdx hdr @?= refShStrNdx ref

  , testCase "rejects input shorter than the 64-byte header" $
      parseHeader (BS.replicate 10 0) @?= Left (TooShort 10)

  , testCase "rejects a non-ELF file (bad magic)" $
      parseHeader (BS.replicate 64 0) @?= Left BadMagic

  , testCase "rejects ELF32 (unsupported class)" $ do
      bytes <- BS.readFile fixtureBinary
      let elf32Class = BS.take 4 bytes <> BS.singleton 1 <> BS.drop 5 bytes
      parseHeader elf32Class @?= Left (UnsupportedClass 1)

  , testCase "rejects big-endian ELF (unsupported data encoding)" $ do
      bytes <- BS.readFile fixtureBinary
      let bigEndian = BS.take 5 bytes <> BS.singleton 2 <> BS.drop 6 bytes
      parseHeader bigEndian @?= Left (UnsupportedData 2)
  ]

data RefHeaderFields = RefHeaderFields
  { refType     :: ElfType
  , refEntry    :: Addr
  , refPhOff    :: Offset
  , refShOff    :: Offset
  , refFlags    :: Word32
  , refPhNum    :: Word16
  , refShNum    :: Word16
  , refShStrNdx :: Word16
  }

readelfHeaderFields :: FilePath -> IO RefHeaderFields
readelfHeaderFields path = parseReadelfHeader <$> readProcess "readelf" ["-h", path] ""

parseReadelfHeader :: String -> RefHeaderFields
parseReadelfHeader out = RefHeaderFields
  { refType     = parseType (fieldValue "Type:")
  , refEntry    = fromIntegral (parseNumber (fieldValue "Entry point address:"))
  , refPhOff    = fromIntegral (parseNumber (fieldValue "Start of program headers:"))
  , refShOff    = fromIntegral (parseNumber (fieldValue "Start of section headers:"))
  , refFlags    = fromIntegral (parseNumber (fieldValue "Flags:"))
  , refPhNum    = fromIntegral (parseNumber (fieldValue "Number of program headers:"))
  , refShNum    = fromIntegral (parseNumber (fieldValue "Number of section headers:"))
  , refShStrNdx = fromIntegral (parseNumber (fieldValue "Section header string table index:"))
  }
  where
    trimmedLines = map (dropWhile isSpace) (lines out)
    fieldValue key =
      fromMaybe (error ("readelf -h output has no " <> key <> " line"))
                (listToMaybe (mapMaybe (stripPrefix key) trimmedLines))

parseNumber :: String -> Integer
parseNumber raw =
  case stripPrefix "0x" token of
    Just hex -> fromMaybe (error ("cannot parse hex value: " <> hex)) (fst <$> listToMaybe (readHex hex))
    Nothing  -> read token
  where
    token = takeWhile (not . isSpace) (dropWhile isSpace raw)

parseType :: String -> ElfType
parseType raw =
  case takeWhile (not . isSpace) (dropWhile isSpace raw) of
    "EXEC" -> ET_EXEC
    "DYN"  -> ET_DYN
    "REL"  -> ET_REL
    "CORE" -> ET_CORE
    "NONE" -> ET_NONE
    other  -> error ("unrecognized readelf Type: " <> other)

programHeaderTests :: TestTree
programHeaderTests = testGroup "parseProgramHeaders"
  [ testCase "reads every program header of the baseline fixture" $
      withFixtureElf $ \elf -> do
        ref <- readelfHeaderFields fixtureBinary
        let phs = progHeaders elf
        length phs @?= fromIntegral (refPhNum ref)

        map (\ph -> (phType ph, phOffset ph, phFlags ph)) (take 1 phs)
          @?= [(PT_PHDR, refPhOff ref, readOnly)]

        case segmentsOfType PT_INTERP elf of
          [interp] -> do
            BS.length (phContents interp) @?= fromIntegral (phFileSz interp)
            BSC.isPrefixOf (BSC.pack "/lib64/ld-linux") (phContents interp) @?= True
          other -> assertFailure ("expected one PT_INTERP, got " <> show (length other))

        map phFlags (segmentsOfType PT_GNU_STACK elf) @?= [readWrite]
        any ((== readExec) . phFlags) (segmentsOfType PT_LOAD elf) @?= True
        any ((== readWrite) . phFlags) (segmentsOfType PT_LOAD elf) @?= True
        null (segmentsOfType (PT_OTHER 0x6474e553) elf) @?= False

  , testCase "slices each segment's contents to its file size" $
      withFixtureElf $ \elf ->
        filter (\ph -> fromIntegral (BS.length (phContents ph)) /= phFileSz ph) (progHeaders elf) @?= []

  , testCase "keeps every PT_LOAD's memory size at least its file size" $
      withFixtureElf $ \elf ->
        filter (\ph -> phMemSz ph < phFileSz ph) (segmentsOfType PT_LOAD elf) @?= []

  , testCase "rejects a program header table beyond the file" $
      parseProgramHeaders (defaultHeader { ehPhOff = 1000000, ehPhNum = 1 }) BS.empty @?= Left ProgramHeaderTableOutOfBounds

  , testCase "rejects a segment whose offset+filesz exceeds the file" $
      parseProgramHeaders (defaultHeader { ehPhOff = 0, ehPhNum = 1 }) outOfBoundsSegment @?= Left (SegmentOutOfBounds 0)
  ]

sectionHeaderTests :: TestTree
sectionHeaderTests = testGroup "parseSectionHeaders"
  [ testCase "reads every section header of the baseline fixture" $
      withFixtureElf $ \elf -> do
        ref <- readelfHeaderFields fixtureBinary
        let shs = sectHeaders elf
        length shs @?= fromIntegral (refShNum ref)

        map (\sh -> (shName sh, shType sh)) (take 1 shs) @?= [("", SHT_NULL)]
        map (\sh -> (shName sh, shType sh)) (take 1 (drop (fromIntegral (refShStrNdx ref)) shs))
          @?= [(".shstrtab", SHT_STRTAB)]

        sectionShape ".interp" elf @?= Just (SHT_PROGBITS, sectionFlags False True False)
        sectionShape ".init" elf @?= Just (SHT_PROGBITS, sectionFlags False True True)
        sectionShape ".init_array" elf @?= Just (SHT_INIT_ARRAY, sectionFlags True True False)
        sectionShape ".bss" elf @?= Just (SHT_NOBITS, sectionFlags True True False)
        fmap fst (sectionShape ".gnu.version" elf) @?= Just (SHT_OTHER 0x6fffffff)

  , testCase "reads .interp from the same bytes as PT_INTERP" $
      withFixtureElf $ \elf ->
        fmap (\sh -> (shOffset sh, shContents sh)) (sectionNamed ".interp" elf)
          @?= fmap (\ph -> (phOffset ph, phContents ph)) (listToMaybe (segmentsOfType PT_INTERP elf))

  , testCase "slices each section's contents to its size, and none for SHT_NOBITS" $
      withFixtureElf $ \elf -> do
        filter (\sh -> shType sh /= SHT_NOBITS && fromIntegral (BS.length (shContents sh)) /= shSize sh) (sectHeaders elf)
          @?= []
        fmap shContents (sectionNamed ".bss" elf) @?= Just BS.empty

  , testCase "treats e_shnum == 0 with e_shoff == 0 as no section headers" $
      parseSectionHeaders (defaultHeader { ehShOff = 0, ehShNum = 0 }) BS.empty @?= Right []

  , testCase "rejects extended section numbering (e_shnum == 0, e_shoff /= 0)" $
      parseSectionHeaders (defaultHeader { ehShOff = 100, ehShNum = 0 }) BS.empty @?= Left ExtendedSectionNumberingUnsupported

  , testCase "rejects a section header table beyond the file" $
      parseSectionHeaders (defaultHeader { ehShOff = 1000000, ehShNum = 1 }) BS.empty @?= Left SectionHeaderTableOutOfBounds

  , testCase "rejects a shstrndx pointing past the section header table" $
      parseSectionHeaders (defaultHeader { ehShOff = 0, ehShNum = 1, ehShStrNdx = 5 }) (BS.replicate 64 0)
        @?= Left StringTableIndexOutOfBounds

  , testCase "rejects extended section numbering (e_shstrndx == SHN_XINDEX)" $
      parseSectionHeaders (defaultHeader { ehShOff = 0, ehShNum = 1, ehShStrNdx = 0xffff }) (BS.replicate 64 0)
        @?= Left ExtendedSectionNumberingUnsupported

  , testCase "reads sections as unnamed when e_shstrndx is SHN_UNDEF" $ do
      bytes <- BS.readFile fixtureBinary
      case parseHeader bytes of
        Left err -> assertFailure ("expected Right, got Left " <> show err)
        Right hdr -> case parseSectionHeaders (hdr { ehShStrNdx = 0 }) bytes of
          Left err -> assertFailure ("expected Right, got Left " <> show err)
          Right shs -> do
            length shs @?= fromIntegral (ehShNum hdr)
            map shName shs @?= replicate (length shs) ""

  , testCase "rejects a section whose offset+size exceeds the file" $
      parseSectionHeaders (defaultHeader { ehShOff = 0, ehShNum = 2, ehShStrNdx = 1 }) outOfBoundsSectionTable
        @?= Left (SectionOutOfBounds 0)
  ]

dynamicEntryTests :: TestTree
dynamicEntryTests = testGroup "parseDynamicEntries"
  [ testCase "reads .dynamic entries of the baseline fixture, excluding the DT_NULL terminator" $
      withFixtureElf $ \elf -> do
        counts <- readelfEntryCounts ["-d"] fixtureBinary
        map (+ 1) [length (dynEntries elf)] @?= counts
        filter ((== DT_NULL) . dynTag) (dynEntries elf) @?= []
        dynamicValue DT_NEEDED elf @?= Just (DynString "libc.so.6")
        any (isOtherTag . dynTag) (dynEntries elf) @?= True

  , testCase "points each address tag at the section it names" $
      withFixtureElf $ \elf -> do
        dynamicValue DT_INIT_ARRAY elf   @?= sectionField shAddr ".init_array" elf
        dynamicValue DT_INIT_ARRAYSZ elf @?= sectionField shSize ".init_array" elf
        dynamicValue DT_FINI_ARRAY elf   @?= sectionField shAddr ".fini_array" elf
        dynamicValue DT_FINI_ARRAYSZ elf @?= sectionField shSize ".fini_array" elf
        dynamicValue DT_GNU_HASH elf     @?= sectionField shAddr ".gnu.hash" elf
        dynamicValue DT_STRTAB elf       @?= sectionField shAddr ".dynstr" elf
        dynamicValue DT_SYMTAB elf       @?= sectionField shAddr ".dynsym" elf

  , testCase "reports no dynamic entries for a statically-linked (no PT_DYNAMIC) binary" $
      parseDynamicEntries [defaultProgramHeader { phType = PT_LOAD }] @?= []
  ]

dynamicStringTests :: TestTree
dynamicStringTests = testGroup "parseDynamicEntries string resolution"
  [ testCase "resolves DT_NEEDED, DT_RPATH and DT_RUNPATH through the DT_STRTAB string table" $
      resolveDynamicValues [stringTableLoad] [(dtStrtab, stringTableVAddr), (dtNeeded, 7), (dtRpath, 1), (dtRunpath, 1)]
        @?= [DynNumber stringTableVAddr, DynString "libc.so.6", DynString "./lib", DynString "./lib"]

  , testCase "keeps numeric tags as numbers" $
      resolveDynamicValues [stringTableLoad] [(dtStrtab, stringTableVAddr), (dtInitArraySz, 8)]
        @?= [DynNumber stringTableVAddr, DynNumber 8]

  , testCase "translates the string table address relative to the PT_LOAD that covers it" $
      resolveDynamicValues [decoyLoad, stringTableLoad] [(dtStrtab, stringTableVAddr), (dtRpath, 1)]
        @?= [DynNumber stringTableVAddr, DynString "./lib"]

  , testCase "leaves a string tag unresolved when there is no DT_STRTAB" $
      resolveDynamicValues [stringTableLoad] [(dtRpath, 1)] @?= [DynUnresolved 1]

  , testCase "leaves a string tag unresolved when DT_STRTAB lies in no PT_LOAD" $
      resolveDynamicValues [stringTableLoad] [(dtStrtab, 0x9000), (dtRpath, 1)]
        @?= [DynNumber 0x9000, DynUnresolved 1]

  , testCase "only maps addresses through PT_LOAD segments" $
      resolveDynamicValues [stringTableLoad { phType = PT_NOTE }] [(dtStrtab, stringTableVAddr), (dtRpath, 1)]
        @?= [DynNumber stringTableVAddr, DynUnresolved 1]

  , testCase "leaves a string tag unresolved when its offset lies past the segment's file bytes" $
      resolveDynamicValues [stringTableLoad] [(dtStrtab, stringTableVAddr), (dtRpath, 0x500)]
        @?= [DynNumber stringTableVAddr, DynUnresolved 0x500]

  , testCase "does not read a string table from the memory-only tail of a PT_LOAD" $
      resolveDynamicValues [stringTableLoad { phMemSz = 0x1000 }] [(dtStrtab, stringTableVAddr + 0x800), (dtRpath, 1)]
        @?= [DynNumber (stringTableVAddr + 0x800), DynUnresolved 1]

  , testCase "does not wrap a string offset that overflows 32 bits" $
      resolveDynamicValues [stringTableLoad] [(dtStrtab, stringTableVAddr), (dtRpath, 0x100000001)]
        @?= [DynNumber stringTableVAddr, DynUnresolved 0x100000001]

  , testCase "leaves a string tag unresolved when its bytes are not valid UTF-8" $
      resolveDynamicValues [stringTableLoad] [(dtStrtab, stringTableVAddr), (dtRpath, invalidUtf8Offset)]
        @?= [DynNumber stringTableVAddr, DynUnresolved invalidUtf8Offset]
  ]

resolveDynamicValues :: [ProgramHeader] -> [(Word64, Word64)] -> [DynamicValue]
resolveDynamicValues loads entries = map dynVal (parseDynamicEntries (loads <> [dynamicSegment entries]))

dynamicSegment :: [(Word64, Word64)] -> ProgramHeader
dynamicSegment entries = defaultProgramHeader
  { phType = PT_DYNAMIC, phFileSz = fromIntegral (BS.length contents), phContents = contents }
  where
    contents = BSL.toStrict (runPut (traverse_ putDynamicEntry (entries <> [(0, 0)])))
    putDynamicEntry (tag, value) = putWord64le tag *> putWord64le value

loadSegmentAt :: Addr -> BS.ByteString -> ProgramHeader
loadSegmentAt vaddr contents = defaultProgramHeader
  { phType = PT_LOAD, phVAddr = vaddr, phFileSz = size, phMemSz = size, phContents = contents }
  where
    size = fromIntegral (BS.length contents)

stringTableLoad :: ProgramHeader
stringTableLoad = loadSegmentAt 0x2000 (BS.replicate 0x40 0x58 <> dynamicStringTable)

decoyLoad :: ProgramHeader
decoyLoad = loadSegmentAt 0 (BS.replicate 0x100 0x58)

stringTableVAddr :: Addr
stringTableVAddr = 0x2040

dynamicStringTable :: BS.ByteString
dynamicStringTable = "\0./lib\0libc.so.6\0" <> BS.pack [0xff, 0xfe, 0]

invalidUtf8Offset :: Word64
invalidUtf8Offset = 17

dtNeeded, dtStrtab, dtRpath, dtInitArraySz, dtRunpath :: Word64
dtNeeded      = 1
dtStrtab      = 5
dtRpath       = 15
dtInitArraySz = 27
dtRunpath     = 29

symbolTests :: TestTree
symbolTests = testGroup "parseSymbols"
  [ testCase "reads .dynsym and .symtab of the baseline fixture" $
      withFixtureElf $ \elf -> do
        counts <- readelfEntryCounts ["--syms"] fixtureBinary
        let (dynamic, static) = partition symIsDynamic (symbols elf)
        [length dynamic, length static] @?= counts

        take 1 dynamic @?= [nullSymbol True]
        take 1 static @?= [nullSymbol False]

        find ((== "__libc_start_main") . symName) dynamic @?= Just Symbol
          { symName      = "__libc_start_main"
          , symValue     = 0
          , symSize      = 0
          , symBind      = STB_GLOBAL
          , symType      = STT_FUNC
          , symShndx     = SHN_UNDEF
          , symIsDynamic = True
          }

  , testCase "places main inside .text of the baseline fixture" $
      withFixtureElf $ \elf ->
        case (find ((== "main") . symName) (filter (not . symIsDynamic) (symbols elf)), sectionIndexed ".text" elf) of
          (Just mainSym, Just (textIndex, text)) -> do
            (symBind mainSym, symType mainSym) @?= (STB_GLOBAL, STT_FUNC)
            symShndx mainSym @?= SHN_INDEX (fromIntegral textIndex)
            (shAddr text <= symValue mainSym && symValue mainSym < shAddr text + shSize text) @?= True
            (symSize mainSym > 0) @?= True
          other -> assertFailure ("expected main and .text, got " <> show other)

  , testCase "reports no symbols when there are no section headers" $
      parseSymbols [] @?= Right []

  , testCase "reports no symbols when no section is a symbol table" $
      parseSymbols [defaultSectionHeader, stringTable "\0"] @?= Right []

  , testCase "decodes binding and type from st_info" $
      parseSymbols [defaultSectionHeader, stringTable "\0var\0", symbolTable SHT_SYMTAB 1 (symbolEntry 1 0x21 3 0x4000 8)]
        @?= Right [Symbol
          { symName      = "var"
          , symValue     = 0x4000
          , symSize      = 8
          , symBind      = STB_WEAK
          , symType      = STT_OBJECT
          , symShndx     = SHN_INDEX 3
          , symIsDynamic = False
          }]

  , testCase "keeps unknown binding/type values and marks .dynsym symbols as dynamic" $
      map (\s -> (symBind s, symType s, symIsDynamic s))
        <$> parseSymbols [defaultSectionHeader, stringTable "\0", symbolTable SHT_DYNSYM 1 (symbolEntry 0 0xad 0 0 0)]
        @?= Right [(STB_OTHER 10, STT_OTHER 13, True)]

  , testCase "ignores a trailing partial entry" $
      length <$> parseSymbols [defaultSectionHeader, stringTable "\0", symbolTable SHT_SYMTAB 1 (symbolEntry 0 0 0 0 0 <> BS.replicate 10 0)]
        @?= Right 1

  , testCase "rejects a symbol table whose sh_link is past the section list" $
      parseSymbols [symbolTable SHT_SYMTAB 5 (symbolEntry 0 0 0 0 0)] @?= Left (SymbolTableLinkInvalid 0)

  , testCase "rejects a symbol table whose sh_link is not a string table" $
      parseSymbols [defaultSectionHeader, symbolTable SHT_SYMTAB 0 (symbolEntry 0 0 0 0 0)] @?= Left (SymbolTableLinkInvalid 1)

  , testCase "rejects a symbol name offset past the end of its string table" $
      parseSymbols [defaultSectionHeader, stringTable "\0", symbolTable SHT_SYMTAB 1 (symbolEntry 0 0 0 0 0 <> symbolEntry 50 0 0 0 0)]
        @?= Left (MalformedSymbolName 2 1)

  , testCase "rejects a symbol name that is not valid UTF-8" $
      parseSymbols [defaultSectionHeader, stringTable (BS.pack [0, 0xff, 0]), symbolTable SHT_SYMTAB 1 (symbolEntry 1 0 0 0 0)]
        @?= Left (MalformedSymbolName 2 0)
  ]

overlayTests :: TestTree
overlayTests = testGroup "detectOverlay"
  [ testCase "reports no overlay for the baseline fixture" $ do
      bytes <- BS.readFile fixtureBinary
      overlayOf bytes @?= Right Nothing

  , testCase "reports bytes appended past the section header table" $ do
      bytes <- BS.readFile fixtureBinary
      let appended = BS.replicate 100 0x41
      overlayOf (bytes <> appended) @?= Right (Just OverlayInfo
        { overlayOffset   = fromIntegral (BS.length bytes)
        , overlaySize     = 100
        , overlayContents = appended
        })

  , testCase "counts the ELF header itself as mapped when a binary has no tables" $
      detectOverlay defaultHeader [] [] (BS.replicate 64 0) @?= Nothing

  , testCase "reports bytes appended to a binary with no tables" $
      detectOverlay defaultHeader [] [] (BS.replicate 70 0x41) @?= Just OverlayInfo
        { overlayOffset   = 64
        , overlaySize     = 6
        , overlayContents = BS.replicate 6 0x41
        }

  , testCase "measures the program header table even with no sections" $
      detectOverlay (defaultHeader { ehPhOff = 0, ehPhNum = 1 }) [] [] (BS.replicate 56 0) @?= Nothing

  , testCase "reports trailing bytes past the last segment of a sectionless binary" $
      detectOverlay (defaultHeader { ehPhOff = 0, ehPhNum = 1 })
        [defaultProgramHeader { phType = PT_LOAD, phOffset = 56, phFileSz = 10 }] [] (BS.replicate 70 0)
        @?= Just OverlayInfo
          { overlayOffset   = 66
          , overlaySize     = 4
          , overlayContents = BS.replicate 4 0
          }

  , testCase "ignores the file size claimed by an SHT_NOBITS section" $
      detectOverlay defaultHeader []
        [ defaultSectionHeader { shType = SHT_PROGBITS, shOffset = 0, shSize = 10 }
        , defaultSectionHeader { shType = SHT_NOBITS, shOffset = 0, shSize = 1000 }
        ]
        (BS.replicate 10 0)
        @?= Nothing
  ]

elfFileTests :: TestTree
elfFileTests = testGroup "parseElf"
  [ testCase "assembles every substructure of the baseline fixture" $
      withFixtureElf $ \elf -> do
        ref <- readelfHeaderFields fixtureBinary
        dynamicCounts <- readelfEntryCounts ["-d"] fixtureBinary
        symbolCounts <- readelfEntryCounts ["--syms"] fixtureBinary
        ehType (elfHeader elf) @?= ET_DYN
        length (progHeaders elf) @?= fromIntegral (refPhNum ref)
        length (sectHeaders elf) @?= fromIntegral (refShNum ref)
        map (+ 1) [length (dynEntries elf)] @?= dynamicCounts
        length (symbols elf) @?= sum symbolCounts
        overlay elf @?= Nothing

  , testCase "propagates a header error" $
      parseElf (BS.replicate 10 0) @?= Left (TooShort 10)

  , testCase "never crashes on a corpus of real system binaries" $ do
      corpus <- systemBinaries
      length corpus > 20 @?= True
      traverse_ assertParseTotal corpus

  , testCase "keeps table lengths consistent with the header on a corpus" $ do
      corpus <- systemBinaries
      traverse_ assertTableLengths corpus
  ]

systemBinaries :: IO [FilePath]
systemBinaries = take 100 <$> (listDirectory "/usr/bin" >>= filterM doesFileExist . map ("/usr/bin/" <>))

assertParseTotal :: FilePath -> IO ()
assertParseTotal path = do
  bytes <- BS.readFile path
  outcome <- try (evaluate (summarize (parseElf bytes)))
  case outcome of
    Left err -> assertFailure (path <> " raised " <> show (err :: SomeException))
    Right _ -> pure ()
  where
    summarize = either (length . show) elfFileSize

elfFileSize :: ElfFile -> Int
elfFileSize elf = length (progHeaders elf) + length (sectHeaders elf) + length (dynEntries elf)
  + sum (map (T.length . symName) (symbols elf))
  + maybe 0 (BS.length . overlayContents) (overlay elf)

assertTableLengths :: FilePath -> IO ()
assertTableLengths path = do
  bytes <- BS.readFile path
  case parseElf bytes of
    Left _ -> pure ()
    Right elf -> do
      length (progHeaders elf) @?= fromIntegral (ehPhNum (elfHeader elf))
      length (sectHeaders elf) @?= fromIntegral (ehShNum (elfHeader elf))

overlayOf :: BS.ByteString -> Either ParserErr (Maybe OverlayInfo)
overlayOf bytes = parseHeader bytes >>= \hdr ->
  detectOverlay hdr <$> parseProgramHeaders hdr bytes <*> parseSectionHeaders hdr bytes <*> pure bytes

withFixtureElf :: (ElfFile -> Assertion) -> Assertion
withFixtureElf check = do
  bytes <- BS.readFile fixtureBinary
  either (\err -> assertFailure ("expected Right, got Left " <> show err)) check (parseElf bytes)

readelfEntryCounts :: [String] -> FilePath -> IO [Int]
readelfEntryCounts flags path = mapMaybe entryCount . lines <$> readProcess "readelf" (flags <> [path]) ""
  where
    entryCount line = case dropWhile (/= "contains") (words line) of
      _ : count : "entries:" : _ -> Just (read count)
      _ -> Nothing

segmentsOfType :: SegmentType -> ElfFile -> [ProgramHeader]
segmentsOfType segmentType = filter ((== segmentType) . phType) . progHeaders

sectionIndexed :: SectionName -> ElfFile -> Maybe (Int, SectionHeader)
sectionIndexed name = find ((== name) . shName . snd) . zip [0 ..] . sectHeaders

sectionNamed :: SectionName -> ElfFile -> Maybe SectionHeader
sectionNamed name = fmap snd . sectionIndexed name

sectionShape :: SectionName -> ElfFile -> Maybe (SectionType, SectionFlags)
sectionShape name = fmap (\sh -> (shType sh, shFlags sh)) . sectionNamed name

sectionField :: (SectionHeader -> Word64) -> SectionName -> ElfFile -> Maybe DynamicValue
sectionField field name = fmap (DynNumber . field) . sectionNamed name

dynamicValue :: DynamicTag -> ElfFile -> Maybe DynamicValue
dynamicValue tag = fmap dynVal . find ((== tag) . dynTag) . dynEntries

isOtherTag :: DynamicTag -> Bool
isOtherTag (DT_OTHER _) = True
isOtherTag _ = False

sectionFlags :: Bool -> Bool -> Bool -> SectionFlags
sectionFlags write alloc exec = SectionFlags { shfWrite = write, shfAlloc = alloc, shfExecInstr = exec }

readOnly, readWrite, readExec :: SegmentFlags
readOnly = SegmentFlags { segReadable = True, segWritable = False, segExecutable = False }
readWrite = SegmentFlags { segReadable = True, segWritable = True, segExecutable = False }
readExec = SegmentFlags { segReadable = True, segWritable = False, segExecutable = True }

nullSymbol :: Bool -> Symbol
nullSymbol isDynamic = Symbol
  { symName      = ""
  , symValue     = 0
  , symSize      = 0
  , symBind      = STB_LOCAL
  , symType      = STT_NOTYPE
  , symShndx     = SHN_UNDEF
  , symIsDynamic = isDynamic
  }

defaultSectionHeader :: SectionHeader
defaultSectionHeader = SectionHeader
  { shName      = ""
  , shType      = SHT_NULL
  , shFlags     = SectionFlags { shfWrite = False, shfAlloc = False, shfExecInstr = False }
  , shAddr      = 0
  , shOffset    = 0
  , shSize      = 0
  , shLink      = 0
  , shInfo      = 0
  , shAddralign = 0
  , shEntsize   = 0
  , shContents  = BS.empty
  }

stringTable :: BS.ByteString -> SectionHeader
stringTable bytes = defaultSectionHeader { shType = SHT_STRTAB, shContents = bytes }

symbolTable :: SectionType -> Word32 -> BS.ByteString -> SectionHeader
symbolTable sectionType link entries = defaultSectionHeader { shType = sectionType, shLink = link, shContents = entries }

symbolEntry :: Word32 -> Word8 -> Word16 -> Word64 -> Word64 -> BS.ByteString
symbolEntry stName stInfo stShndx stValue stSize = BSL.toStrict $ runPut $ do
  putWord32le stName
  putWord8 stInfo
  putWord8 0           -- st_other
  putWord16le stShndx
  putWord64le stValue
  putWord64le stSize

defaultProgramHeader :: ProgramHeader
defaultProgramHeader = ProgramHeader
  { phType     = PT_NULL
  , phFlags    = SegmentFlags { segReadable = False, segWritable = False, segExecutable = False }
  , phOffset   = 0
  , phVAddr    = 0
  , phPAddr    = 0
  , phFileSz   = 0
  , phMemSz    = 0
  , phAlign    = 0
  , phContents = BS.empty
  }

defaultHeader :: ElfHeader
defaultHeader = ElfHeader
  { ehType = ET_EXEC
  , ehMachine = EM_OTHER 0
  , ehVersion = 1
  , ehEntry = 0
  , ehPhOff = 0
  , ehShOff = 0
  , ehFlags = 0
  , ehPhNum = 0
  , ehShNum = 0
  , ehShStrNdx = 0
  , ehOsAbi = ELFOSABI_SYSV
  }

outOfBoundsSegment :: BS.ByteString
outOfBoundsSegment = BSL.toStrict $ runPut $ do
  putWord32le 1
  putWord32le 5
  putWord64le 1000
  putWord64le 0
  putWord64le 0
  putWord64le 10
  putWord64le 10
  putWord64le 0x1000

sectionHeaderEntry :: Word32 -> Word64 -> Word64 -> Word64 -> BS.ByteString
sectionHeaderEntry shType_ shOffset_ shSize_ shFlags_ = BSL.toStrict $ runPut $ do
  putWord32le 0        -- sh_name
  putWord32le shType_
  putWord64le shFlags_
  putWord64le 0        -- sh_addr
  putWord64le shOffset_
  putWord64le shSize_
  putWord32le 0        -- sh_link
  putWord32le 0        -- sh_info
  putWord64le 0        -- sh_addralign
  putWord64le 0        -- sh_entsize

outOfBoundsSectionTable :: BS.ByteString
outOfBoundsSectionTable =
  sectionHeaderEntry 1 1000 10 0 <> sectionHeaderEntry 3 128 1 0 <> BS.singleton 0
