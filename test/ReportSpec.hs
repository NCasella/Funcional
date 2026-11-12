{-# LANGUAGE OverloadedStrings #-}
module ReportSpec (tests) where

import qualified Data.ByteString as BS
import Data.List (nub)
import Data.Maybe (isNothing)
import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import Elf.Dump (Row (..), Table (..), dumpTables, renderTables)
import Elf.Types
import Fixtures (craftedFixtures, withFixtureElf)
import Indicators.Static (extractIndicators)
import Indicators.Types
import Report (annotationsAt, renderReport)

tests :: TestTree
tests = testGroup "Report" [ annotationsAtTests, renderReportTests, fixtureCorpusTests ]

fixtureCorpusTests :: TestTree
fixtureCorpusTests = testGroup "renderReport over the crafted fixture corpus" (map checkEveryLocusAnnotated craftedFixtures)

checkEveryLocusAnnotated :: String -> TestTree
checkEveryLocusAnnotated name = testCase (name <> " annotates exactly one existing row per indicator locus") $
  withFixtureElf name $ \elf ->
    let indicators = extractIndicators elf
        loci = nub [ locus | Indicator locus _ <- indicators ]
    in (filter (isNothing . (`rowAt` elf)) loci, length (changedLines (plainDump elf) (renderReport elf indicators)))
         @?= ([], length loci)

annotationsAtTests :: TestTree
annotationsAtTests = testGroup "annotationsAt"
  [ testCase "gives one annotation for an indicator at the asked locus" $
      length (annotationsAt [writableExecutableAt 1] (AtSegment 1)) @?= 1

  , testCase "gives no annotation for a locus no indicator names" $
      length (annotationsAt [writableExecutableAt 1] (AtSegment 0)) @?= 0

  , testCase "gives one annotation per indicator sharing a locus" $
      length (annotationsAt [entryOutsideExec, entryOutsideExec] AtHeader) @?= 2

  , testCase "distinguishes different indicator kinds" $
      annotationsAt [Indicator AtHeader (SegmentWX (SegmentInfo 0x2000 0x500))] AtHeader
        /= annotationsAt [entryOutsideExec] AtHeader
        @?= True

  , testCase "never gives an empty annotation" $
      any T.null (annotationsAt [writableExecutableAt 0, Indicator (AtSegment 0) (EntryNotInExecLoad 0x10)] (AtSegment 0))
        @?= False

  , testCase "describes an overlay without reproducing its bytes" $
      map ((< payloadSize) . T.length) (annotationsAt [Indicator AtOverlay (Overlay largePayload)] AtOverlay)
        @?= [True]
  ]

payloadSize :: Int
payloadSize = 4096

largePayload :: OverlayInfo
largePayload = OverlayInfo
  { overlayOffset = 0x5000, overlaySize = fromIntegral payloadSize, overlayContents = BS.replicate payloadSize 0xaa }

renderReportTests :: TestTree
renderReportTests = testGroup "renderReport"
  [ testCase "is the plain dump when there are no indicators" $
      withFixtureElf "baseline" $ \elf -> renderReport elf [] @?= plainDump elf

  , testCase "changes exactly one line of the dump for one indicator" $
      withFixtureElf "baseline" $ \elf ->
        length (changedLines (plainDump elf) (renderReport elf [writableExecutableAt 3])) @?= 1

  , testCase "annotates the row the indicator's locus names" $
      withFixtureElf "baseline" $ \elf ->
        fmap (\row -> all (\line -> all (`T.isInfixOf` line) (rowCells row)) (changedLines (plainDump elf) (renderReport elf [writableExecutableAt 3])))
          (rowAt (AtSegment 3) elf)
          @?= Just True
  ]

writableExecutableAt :: Int -> Indicator
writableExecutableAt index = Indicator (AtSegment index) (SegmentWX (SegmentInfo 0x2000 0x500))

entryOutsideExec :: Indicator
entryOutsideExec = Indicator AtHeader (EntryNotInExecLoad 0x3010)

plainDump :: ElfFile -> T.Text
plainDump = renderTables (const []) . dumpTables

changedLines :: T.Text -> T.Text -> [T.Text]
changedLines before after =
  [ afterLine | (beforeLine, afterLine) <- zip (T.lines before) (T.lines after), beforeLine /= afterLine ]

rowAt :: Locus -> ElfFile -> Maybe Row
rowAt locus elf = case filter ((== Just locus) . rowLocus) (concatMap tableRows (dumpTables elf)) of
  row : _ -> Just row
  []      -> Nothing
