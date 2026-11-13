module Elf.Parser.Header (parseHeader) where

import Data.Binary.Get (Get, getByteString, getWord16le, getWord32le, getWord64le, getWord8, runGet, skip)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.Word (Word16, Word32, Word8)

import Elf.Parser.Internal (ParserErr (..), headerSize)
import Elf.Types

elfMagic :: BS.ByteString
elfMagic = BS.pack [0x7f, 0x45, 0x4c, 0x46]

data RawHeader = RawHeader{ 
  rawMagic :: BS.ByteString,
  rawClass :: Word8,
  rawData :: Word8,
  rawOsAbi:: Word8,
  rawType :: Word16,
  rawMachine :: Word16,
  rawVersion :: Word32,
  rawEntry :: Addr,
  rawPhOff :: Offset,
  rawShOff :: Offset,
  rawFlags  :: Word32,
  rawPhNum :: Word16,
  rawShNum :: Word16,
  rawShStrNdx :: Word16
  }

getRawHeader :: Get RawHeader
getRawHeader =
  RawHeader
    <$> getByteString 4   -- magic
    <*> getWord8          -- class
    <*> getWord8          -- data
    <*  getWord8          -- ei_version 
    <*> getWord8          -- osabi
    <*  getWord8          -- ei_abiversion 
    <*  skip 7            -- ei_pad
    <*> getWord16le       -- e_type
    <*> getWord16le       -- e_machine
    <*> getWord32le       -- e_version
    <*> getWord64le       -- e_entry
    <*> getWord64le       -- e_phoff
    <*> getWord64le       -- e_shoff
    <*> getWord32le       -- e_flags
    <*  getWord16le       -- e_ehsize 
    <*  getWord16le       -- e_phentsize 
    <*> getWord16le       -- e_phnum
    <*  getWord16le       -- e_shentsize 
    <*> getWord16le       -- e_shnum
    <*> getWord16le       -- e_shstrndx

toElfType :: Word16 -> ElfType
toElfType 0 = ET_NONE
toElfType 1 = ET_REL
toElfType 2 = ET_EXEC
toElfType 3 = ET_DYN
toElfType 4 = ET_CORE
toElfType n = ET_OTHER n

toMachineType :: Word16 -> MachineType
toMachineType 0x3e = EM_X86_64
toMachineType 0xb7 = EM_AARCH64
toMachineType 0xf3 = EM_RISCV
toMachineType n = EM_OTHER n

toOSAbiIdentifier :: Word8 -> OSAbiIdentifier
toOSAbiIdentifier 0 = ELFOSABI_SYSV
toOSAbiIdentifier 3 = ELFOSABI_GNU
toOSAbiIdentifier n = ELFOSABI_OTHER n

toElfHeader :: RawHeader -> Either ParserErr ElfHeader
toElfHeader raw
  | rawMagic raw /= elfMagic = Left BadMagic
  | rawClass raw /= 2 = Left (UnsupportedClass (rawClass raw))
  | rawData raw /= 1 = Left (UnsupportedData (rawData raw))
  | otherwise = Right ElfHeader{ 
    ehType = toElfType (rawType raw),
    ehMachine = toMachineType (rawMachine raw),
    ehVersion = rawVersion raw,
    ehEntry = rawEntry raw,
    ehPhOff = rawPhOff raw,
    ehShOff = rawShOff raw,
    ehFlags = rawFlags raw,
    ehPhNum = rawPhNum raw,
    ehShNum = rawShNum raw,
    ehShStrNdx = rawShStrNdx raw,
    ehOsAbi = toOSAbiIdentifier (rawOsAbi raw)
    }

parseHeader :: BS.ByteString -> Either ParserErr ElfHeader
parseHeader bs
  | BS.length bs < headerSize = Left (TooShort (BS.length bs))
  | otherwise = toElfHeader (runGet getRawHeader (BSL.fromStrict (BS.take headerSize bs)))
