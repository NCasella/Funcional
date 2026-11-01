module Main (main) where
import Elf.Parser (ParserErr)
import Options.Applicative ( Parser, argument, metavar, str, execParser, info, helper, fullDesc, progDesc, (<**>) )
import Control.Exception (IOException, try)
import System.Exit (ExitCode (ExitFailure), exitWith)
import System.IO (hPutStrLn, stderr)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text.IO as TIO
import Data.Bifunctor (first)
import Data.Functor ((<&>))
import Elf.Parser (     parseElf)
import Indicators.Static (extractIndicators)
import Report (renderReport)

data ArgOptions =ArgOptions {filePath :: FilePath}
data CliError= Unreadable IOException | Unparseable ParserErr deriving (Eq, Show)

optionsParser ::Parser ArgOptions
optionsParser = ArgOptions <$> argument str (metavar "FILE") 


main :: IO()
main = do 
   opts <- execParser (info (optionsParser <**> helper) (fullDesc <> progDesc "Static triage of an ELF64 binary"))
   readResult <- try (BS.readFile (filePath opts))
   either reportFailure TIO.putStr (analyseReadResult readResult)

analyseReadResult :: Either IOException BS.ByteString -> Either CliError Text
analyseReadResult readResult = let report elf=renderReport elf (extractIndicators elf) in
    first Unreadable readResult >>= first Unparseable . parseElf<&> report


reportFailure::CliError -> IO()
reportFailure cliError = do 
    hPutStrLn stderr ("elf-audit: " <> show cliError)
    exitWith (mapExitCode cliError)

mapExitCode::CliError -> ExitCode
mapExitCode (Unreadable _) = ExitFailure 2
mapExitCode (Unparseable _)= ExitFailure 3

