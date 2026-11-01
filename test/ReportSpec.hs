{-# LANGUAGE OverloadedStrings #-}
module ReportSpec (tests) where

import qualified Data.ByteString as BS
import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))

import Elf.Dump (Row (..), Table (..), dumpTables, renderTables)
import Elf.Parser (parseElf)
import Elf.Types
import Indicators.Types
import Report (annotationsAt, renderReport)

fixtureBinary :: FilePath
fixtureBinary = "test/fixtures/tiny"

tests :: TestTree
tests = testGroup "Report" [ annotationsAtTests, renderReportTests ]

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
  ]

renderReportTests :: TestTree
renderReportTests = testGroup "renderReport"
  [ testCase "is the plain dump when there are no indicators" $
      withFixtureElf $ \elf -> renderReport elf [] @?= plainDump elf

  , testCase "changes exactly one line of the dump for one indicator" $
      withFixtureElf $ \elf ->
        length (changedLines (plainDump elf) (renderReport elf [writableExecutableAt 3])) @?= 1

  , testCase "annotates the row the indicator's locus names" $
      withFixtureElf $ \elf ->
        fmap (\row -> all (T.isInfixOf (rowText row)) (changedLines (plainDump elf) (renderReport elf [writableExecutableAt 3])))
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

withFixtureElf :: (ElfFile -> Assertion) -> Assertion
withFixtureElf check = do
  bytes <- BS.readFile fixtureBinary
  either (\err -> assertFailure ("expected Right, got Left " <> show err)) check (parseElf bytes)
