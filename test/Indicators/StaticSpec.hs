{-# LANGUAGE OverloadedStrings #-}
module Indicators.StaticSpec (tests) where

import qualified Data.ByteString as BS
import Data.Foldable (traverse_)
import Data.List (sort, sortOn)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Word (Word8, Word64)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (Gen, Positive (..), arbitrary, forAll, shuffle, testProperty)

import Elf.Types
import Fixtures (withFixtureElf)
import Indicators.Static (entropySizeFloor, extractEntryNotInExecLoadIndicators, extractIndicators,
  extractOverlayIndicators, extractRunPathIndicators, extractSectionEntropyIndicators, extractSegmentWXIndicators,
  measureShannonEntropy)
import Indicators.Types

tests :: TestTree
tests = testGroup "Indicators.Static"
  [ segmentWXTests, entryNotInExecLoadTests, shannonEntropyTests, sectionEntropyTests, overlayTests, runPathTests
  , fixtureCorpusTests ]

fixtureCorpusTests :: TestTree
fixtureCorpusTests = testGroup "extractIndicators over the crafted fixture corpus"
  (map checkFixtureTrips fixtureExpectations <> fixtureEntropyTests)

data Tag = TagSegmentWX | TagEntryNotInExecLoad | TagRunPath Text | TagOverlay Word64
  deriving (Eq, Ord, Show)

fixtureExpectations :: [(String, [Tag])]
fixtureExpectations =
  [ ("baseline",     [])
  , ("selfmod",      [TagSegmentWX])
  , ("combo",        [TagSegmentWX, TagEntryNotInExecLoad])
  , ("entry_data",   [TagEntryNotInExecLoad])
  , ("dropper",      [TagOverlay 8192])
  , ("packed",       [])
  , ("stripped",     [])
  , ("rpath_hijack", [TagRunPath "."])
  , ("combined_bin", [TagSegmentWX, TagRunPath ".", TagOverlay 8192])
  ]

checkFixtureTrips :: (String, [Tag]) -> TestTree
checkFixtureTrips (name, expected) = testCase (name <> " trips " <> show expected) $
  withFixtureElf name $ \elf -> sort (mapMaybe summarizeIndicator (extractIndicators elf)) @?= sort expected

summarizeIndicator :: Indicator -> Maybe Tag
summarizeIndicator (Indicator _ kind) = case kind of
  SegmentWX _          -> Just TagSegmentWX
  EntryNotInExecLoad _ -> Just TagEntryNotInExecLoad
  RunPath path         -> Just (TagRunPath path)
  Overlay info         -> Just (TagOverlay (overlaySize info))
  SectionEntropy _ _   -> Nothing

fixtureEntropyTests :: [TestTree]
fixtureEntropyTests =
  [ testCase "reads the RC4-sealed section as the highest-entropy section, near 8 bits" $
      traverse_ (\name -> withFixtureElf name $ \elf ->
        fmap (fmap (> 7.9)) (listToMaybe (sortOn (Down . snd) (readSectionEntropies elf))) @?= Just (".sealed", True))
        ["packed", "combined_bin"]

  , testCase "reads no section of baseline anywhere near random" $
      withFixtureElf "baseline" $ \elf -> filter ((> 7) . snd) (readSectionEntropies elf) @?= []

  , testCase "measures no section once section headers are stripped" $
      withFixtureElf "stripped" $ \elf -> readSectionEntropies elf @?= []
  ]

readSectionEntropies :: ElfFile -> [(SectionName, Double)]
readSectionEntropies elf = [ (name, reading) | Indicator _ (SectionEntropy name reading) <- extractIndicators elf ]

runPathTests :: TestTree
runPathTests = testGroup "extractRunPathIndicators"
  [ testCase "reports a DT_RPATH by its position in the dynamic table" $
      extractRunPathIndicators [neededEntry "libc.so.6", DynamicEntry DT_STRTAB (DynNumber 0x468), rpathEntry "./lib"]
        @?= [Indicator (AtDynEntry 2) (RunPath "./lib")]

  , testCase "reports a DT_RUNPATH as well" $
      extractRunPathIndicators [runpathEntry "/opt/app/lib"] @?= [Indicator (AtDynEntry 0) (RunPath "/opt/app/lib")]

  , testCase "reports an $ORIGIN-relative path unjudged, leaving the verdict to the classifier" $
      extractRunPathIndicators [runpathEntry "$ORIGIN/../lib"] @?= [Indicator (AtDynEntry 0) (RunPath "$ORIGIN/../lib")]

  , testCase "keeps a colon-separated search list as one raw value" $
      extractRunPathIndicators [rpathEntry "/opt/lib:."] @?= [Indicator (AtDynEntry 0) (RunPath "/opt/lib:.")]

  , testCase "reports one indicator per search path entry in the table" $
      extractRunPathIndicators [rpathEntry ".", runpathEntry "/opt/lib"]
        @?= [Indicator (AtDynEntry 0) (RunPath "."), Indicator (AtDynEntry 1) (RunPath "/opt/lib")]

  , testCase "ignores other string-valued tags" $
      extractRunPathIndicators [neededEntry "libc.so.6"] @?= []

  , testCase "skips a search path whose string could not be resolved" $
      extractRunPathIndicators [DynamicEntry DT_RPATH (DynUnresolved 0x500)] @?= []
  ]

neededEntry, rpathEntry, runpathEntry :: Text -> DynamicEntry
neededEntry  = DynamicEntry DT_NEEDED . DynString
rpathEntry   = DynamicEntry DT_RPATH . DynString
runpathEntry = DynamicEntry DT_RUNPATH . DynString

overlayTests :: TestTree
overlayTests = testGroup "extractOverlayIndicators"
  [ testCase "reports trailing bytes at the overlay locus" $
      extractOverlayIndicators (Just appendedPayload) @?= [Indicator AtOverlay (Overlay appendedPayload)]

  , testCase "reports nothing when there is no overlay" $
      extractOverlayIndicators Nothing @?= []
  ]

appendedPayload :: OverlayInfo
appendedPayload = OverlayInfo { overlayOffset = 0x3700, overlaySize = 16, overlayContents = BS.replicate 16 0xaa }

shannonEntropyTests :: TestTree
shannonEntropyTests = testGroup "measureShannonEntropy"
  [ testProperty "stays within 0 to 8 bits per byte" $
      forAll arbitraryBytes $ \bytes ->
        let reading = measureShannonEntropy (BS.pack bytes) in 0 <= reading && reading <= 8 + tolerance

  , testProperty "never exceeds log2 of the byte count" $
      forAll arbitraryBytes $ \bytes ->
        measureShannonEntropy (BS.pack bytes) <= logBase 2 (fromIntegral (max 1 (length bytes))) + tolerance

  , testProperty "does not depend on byte order" $
      forAll arbitraryBytes $ \bytes -> forAll (shuffle bytes) $ \shuffled ->
        measureShannonEntropy (BS.pack shuffled) `isCloseTo` measureShannonEntropy (BS.pack bytes)

  , testProperty "is zero for a run of one repeated byte" $
      \byte (Positive count) -> measureShannonEntropy (BS.replicate count byte) `isCloseTo` 0

  , testProperty "is one bit for two byte values in equal measure" $
      \(Positive pairs) -> measureShannonEntropy (BS.pack (concat (replicate pairs [0x00, 0xff]))) `isCloseTo` 1

  , testCase "is eight bits when every byte value appears once" $
      assertBool "expected 8 bits per byte" (measureShannonEntropy allByteValues `isCloseTo` 8)

  , testCase "is zero for no bytes at all" $
      measureShannonEntropy BS.empty @?= 0
  ]

sectionEntropyTests :: TestTree
sectionEntropyTests = testGroup "extractSectionEntropyIndicators"
  [ testCase "reports a section at the size floor by its position in the section table" $
      extractSectionEntropyIndicators [section ".text" (BS.replicate 10 0x90), section ".data" (zeroes entropySizeFloor)]
        @?= [Indicator (AtSection 1) (SectionEntropy ".data" 0)]

  , testCase "skips a section one byte under the size floor" $
      extractSectionEntropyIndicators [section ".small" (zeroes (entropySizeFloor - 1))] @?= []

  , testCase "carries the measured entropy of the section's bytes" $
      case extractSectionEntropyIndicators [section ".packed" allByteValues] of
        [Indicator (AtSection 0) (SectionEntropy ".packed" reading)] ->
          assertBool ("expected about 8 bits per byte, got " <> show reading) (reading `isCloseTo` 8)
        other -> assertFailure ("expected one reading for .packed, got " <> show other)
  ]

arbitraryBytes :: Gen [Word8]
arbitraryBytes = arbitrary

allByteValues :: BS.ByteString
allByteValues = BS.pack [minBound .. maxBound]

zeroes :: Int -> BS.ByteString
zeroes count = BS.replicate count 0

tolerance :: Double
tolerance = 1e-9

isCloseTo :: Double -> Double -> Bool
isCloseTo actual expected = abs (actual - expected) < tolerance

entryNotInExecLoadTests :: TestTree
entryNotInExecLoadTests = testGroup "extractEntryNotInExecLoadIndicators"
  [ testCase "accepts an entry point inside an executable PT_LOAD" $
      extractEntryNotInExecLoadIndicators (headerWithEntry 0x1040) [segment PT_LOAD readExec 0x1000 0x100]
        @?= []

  , testCase "reports an entry point inside a non-executable PT_LOAD" $
      extractEntryNotInExecLoadIndicators (headerWithEntry 0x3010)
        [segment PT_LOAD readExec 0x1000 0x100, segment PT_LOAD readWrite 0x3000 0x200]
        @?= [Indicator AtHeader (EntryNotInExecLoad 0x3010)]

  , testCase "reports an entry point one byte past the end of an executable PT_LOAD" $
      extractEntryNotInExecLoadIndicators (headerWithEntry 0x1100) [segment PT_LOAD readExec 0x1000 0x100]
        @?= [Indicator AtHeader (EntryNotInExecLoad 0x1100)]

  , testCase "does not count an executable segment that is not PT_LOAD" $
      extractEntryNotInExecLoadIndicators (headerWithEntry 0x1040) [segment PT_NOTE readExec 0x1000 0x100]
        @?= [Indicator AtHeader (EntryNotInExecLoad 0x1040)]

  , testCase "treats a zero entry point as no entry point, like a shared library" $
      extractEntryNotInExecLoadIndicators (headerWithEntry 0) [segment PT_LOAD readOnly 0 0x600]
        @?= []
  ]

segmentWXTests :: TestTree
segmentWXTests = testGroup "extractSegmentWXIndicators"
  [ testCase "reports a PT_LOAD mapped both writable and executable" $
      extractSegmentWXIndicators [segment PT_LOAD readExec 0x1000 0x100, segment PT_LOAD readWriteExec 0x2000 0x500]
        @?= [Indicator (AtSegment 1) (SegmentWX (SegmentInfo 0x2000 0x500))]

  , testCase "locates a W+X segment by its position in the whole program header table" $
      extractSegmentWXIndicators
        [ segment PT_PHDR readExec 0 0x40, segment PT_LOAD readExec 0x1000 0x100
        , segment PT_LOAD readWrite 0x3000 0x200, segment PT_LOAD readWriteExec 0x4000 0x80 ]
        @?= [Indicator (AtSegment 3) (SegmentWX (SegmentInfo 0x4000 0x80))]

  , testCase "ignores an ordinary writable data segment" $
      extractSegmentWXIndicators [segment PT_LOAD readWrite 0x3000 0x200] @?= []

  , testCase "leaves an executable PT_GNU_STACK to the hardening audit" $
      extractSegmentWXIndicators [segment PT_GNU_STACK readWriteExec 0 0] @?= []
  ]

segment :: SegmentType -> SegmentFlags -> Addr -> Word64 -> ProgramHeader
segment segmentType flags vaddr memsz = ProgramHeader
  { phType     = segmentType
  , phFlags    = flags
  , phOffset   = 0
  , phVAddr    = vaddr
  , phPAddr    = vaddr
  , phFileSz   = memsz
  , phMemSz    = memsz
  , phAlign    = 0x1000
  , phContents = BS.empty
  }

section :: SectionName -> BS.ByteString -> SectionHeader
section name contents = SectionHeader
  { shName      = name
  , shType      = SHT_PROGBITS
  , shFlags     = SectionFlags { shfWrite = False, shfAlloc = True, shfExecInstr = False }
  , shAddr      = 0
  , shOffset    = 0
  , shSize      = fromIntegral (BS.length contents)
  , shLink      = 0
  , shInfo      = 0
  , shAddralign = 1
  , shEntsize   = 0
  , shContents  = contents
  }

headerWithEntry :: Addr -> ElfHeader
headerWithEntry entry = ElfHeader
  { ehType     = ET_DYN
  , ehMachine  = EM_X86_64
  , ehVersion  = 1
  , ehEntry    = entry
  , ehPhOff    = 64
  , ehShOff    = 0
  , ehFlags    = 0
  , ehPhNum    = 0
  , ehShNum    = 0
  , ehShStrNdx = 0
  , ehOsAbi    = ELFOSABI_SYSV
  }

readOnly, readExec, readWrite, readWriteExec :: SegmentFlags
readOnly      = SegmentFlags { segReadable = True, segWritable = False, segExecutable = False }
readExec      = SegmentFlags { segReadable = True, segWritable = False, segExecutable = True }
readWrite     = SegmentFlags { segReadable = True, segWritable = True,  segExecutable = False }
readWriteExec = SegmentFlags { segReadable = True, segWritable = True,  segExecutable = True }
