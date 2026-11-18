{-# LANGUAGE OverloadedStrings #-}

module Elf.Parser.SpecSupport ( fixtureBinary , RefHeaderFields (..) , readelfHeaderFields
  , readelfEntryCounts , segmentsOfType , sectionIndexed , sectionNamed , defaultHeader
  , defaultProgramHeader , defaultSectionHeader ) where

import qualified Data.ByteString as BS
import Data.Char (isSpace)
import Data.List (find, stripPrefix)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Word (Word16, Word32)
import Numeric (readHex)
import System.Process (readProcess)

import Elf.Types

fixtureBinary :: FilePath
fixtureBinary = "test/fixtures/baseline.out"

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
