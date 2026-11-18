module Elf.Parser.ProgramHeaderSpec (tests) where

import Data.Binary.Put (putWord32le, putWord64le, runPut)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as BSL
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import Elf.Parser (ParserErr (..), parseProgramHeaders)
import Elf.Parser.SpecSupport (RefHeaderFields (..), defaultHeader, fixtureBinary, readelfHeaderFields, segmentsOfType)
import Elf.Types
import Fixtures (withFixtureElf)

tests :: TestTree
tests = testGroup "parseProgramHeaders"
  [ testCase "reads every program header of the baseline fixture" $
      withFixtureElf "baseline" $ \elf -> do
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
      withFixtureElf "baseline" $ \elf ->
        filter (\ph -> fromIntegral (BS.length (phContents ph)) /= phFileSz ph) (progHeaders elf) @?= []

  , testCase "keeps every PT_LOAD's memory size at least its file size" $
      withFixtureElf "baseline" $ \elf ->
        filter (\ph -> phMemSz ph < phFileSz ph) (segmentsOfType PT_LOAD elf) @?= []

  , testCase "rejects a program header table beyond the file" $
      parseProgramHeaders (defaultHeader { ehPhOff = 1000000, ehPhNum = 1 }) BS.empty @?= Left ProgramHeaderTableOutOfBounds

  , testCase "rejects a segment whose offset+filesz exceeds the file" $
      parseProgramHeaders (defaultHeader { ehPhOff = 0, ehPhNum = 1 }) outOfBoundsSegment @?= Left (SegmentOutOfBounds 0)
  ]

readOnly, readWrite, readExec :: SegmentFlags
readOnly = SegmentFlags { segReadable = True, segWritable = False, segExecutable = False }
readWrite = SegmentFlags { segReadable = True, segWritable = True, segExecutable = False }
readExec = SegmentFlags { segReadable = True, segWritable = False, segExecutable = True }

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
