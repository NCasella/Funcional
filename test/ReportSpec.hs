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
import Report (renderReport)

tests :: TestTree
tests = testGroup "Report" [ renderReportTests, fixtureCorpusTests ]

fixtureCorpusTests :: TestTree
fixtureCorpusTests = testGroup "renderReport over the crafted fixture corpus" (map checkEveryLocusAnnotated craftedFixtures)

checkEveryLocusAnnotated :: String -> TestTree
checkEveryLocusAnnotated name = testCase (name <> " annotates exactly one existing row per indicator locus") $
  withFixtureElf name $ \elf ->
    let indicators = extractIndicators elf
        loci = nub [ locus | Indicator locus _ <- indicators ]
    in (filter (isNothing . (`rowAt` elf)) loci, length (changedLines (plainDump elf) (renderReport elf indicators)))
         @?= ([], length loci)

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

  , testCase "folds every indicator sharing a locus into that one row" $
      withFixtureElf "baseline" $ \elf ->
        let twice = renderReport elf [entryOutsideExec, entryOutsideExec]
        in (length (changedLines (plainDump elf) twice), twice /= renderReport elf [entryOutsideExec]) @?= (1, True)

  , testCase "distinguishes different indicator kinds at one locus" $
      withFixtureElf "baseline" $ \elf ->
        renderReport elf [Indicator AtHeader (SegmentWX (SegmentInfo 0x2000 0x500))] /= renderReport elf [entryOutsideExec]
          @?= True

  , testCase "describes an overlay without reproducing its bytes" $
      withFixtureElf "dropper" $ \elf ->
        map ((< payloadSize) . T.length)
          (changedLines (plainDump elf) (renderReport elf [Indicator AtOverlay (Overlay largePayload)]))
          @?= [True]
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
