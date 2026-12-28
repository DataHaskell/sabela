module Data.Text.IO (
    putStr,
    putStrLn,
    readFile,
    writeFile,
) where

import Data.Text (Text, pack, unpack)
import Prelude hiding (putStr, putStrLn, readFile, writeFile)
import qualified Prelude as P

putStr :: Text -> IO ()
putStr = P.putStr . unpack

putStrLn :: Text -> IO ()
putStrLn = P.putStrLn . unpack

readFile :: FilePath -> IO Text
readFile p = pack <$> P.readFile p

writeFile :: FilePath -> Text -> IO ()
writeFile p = P.writeFile p . unpack
