module Elf.Parser ( ParserErr (..) , parseHeader , parseProgramHeaders ,
  parseSectionHeaders , parseDynamicEntries , parseSymbols , detectOverlay ,
  extractStrings , parseElf ) where

import qualified Data.ByteString as BS

import Elf.Parser.Dynamic (parseDynamicEntries)
import Elf.Parser.Header (parseHeader)
import Elf.Parser.Internal (ParserErr (..))
import Elf.Parser.Overlay (detectOverlay)
import Elf.Parser.ProgramHeader (parseProgramHeaders)
import Elf.Parser.SectionHeader (parseSectionHeaders)
import Elf.Parser.Strings (extractStrings)
import Elf.Parser.Symbol (parseSymbols)
import Elf.Types

toElfFile :: BS.ByteString -> ElfHeader -> [SectionHeader] -> [ProgramHeader] -> [Symbol] -> ElfFile
toElfFile fileBytes hdr shs phs syms = ElfFile{
  elfHeader   = hdr,
  progHeaders = phs,
  sectHeaders = shs,
  dynEntries  = parseDynamicEntries phs,
  symbols     = syms,
  strings     = extractStrings hdr shs overlayInfo,
  overlay     = overlayInfo
  }
  where
    overlayInfo = detectOverlay hdr phs shs fileBytes

parseElf :: BS.ByteString -> Either ParserErr ElfFile
parseElf fileBytes = do
  header<-parseHeader fileBytes
  sectionHeaders <- parseSectionHeaders header fileBytes 
  toElfFile fileBytes header  sectionHeaders <$> parseProgramHeaders header fileBytes <*>parseSymbols sectionHeaders

  --parseHeader fileBytes >>= \hdr ->
  --  parseSectionHeaders hdr fileBytes >>= \shs ->
  --    toElfFile fileBytes hdr shs <$> parseProgramHeaders hdr fileBytes <*> parseSymbols shs
