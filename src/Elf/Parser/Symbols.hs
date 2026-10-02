module Elf.Parser.Symbols where

import Data.Word (Word32, Word64,Word8, Word16)

data RawSymbolTable=RawSymbolTable{
    rawStName::Word32,
    rawStValue:: Addr,
    rawStSize :: Word64,
    rawStInfo :: Word8,
    rawStShndx:: Word16,
}

getRawSymbolTable::Get RawSymbolTable
getRawSymbolTable = RawSymbolTable <>