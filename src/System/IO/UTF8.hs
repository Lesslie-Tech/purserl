module System.IO.UTF8 where

import Prelude

import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Protolude (ordNub)

-- | Unfortunately ByteString's readFile does not convert line endings on
-- Windows, so we have to do it ourselves
fixCRLF :: BS.ByteString -> BS.ByteString
fixCRLF bytes
  | BS.notElem 13 bytes = bytes
  | otherwise = BS.intercalate (BS.singleton 10) (splitCRLF bytes)
  where
  splitCRLF bs = case BS.breakSubstring (BS.pack [13, 10]) bs of
    (before, rest)
      | BS.null rest -> [before]
      | otherwise -> before : splitCRLF (BS.drop 2 rest)

readUTF8FilesT :: [FilePath] -> IO [(FilePath, Text)]
readUTF8FilesT =
  traverse (\inFile -> (inFile, ) <$> readUTF8FileT inFile) . ordNub

readUTF8FileT :: FilePath -> IO Text
readUTF8FileT inFile =
  fmap (TE.decodeUtf8 . fixCRLF) (BS.readFile inFile)

writeUTF8FileT :: FilePath -> Text -> IO ()
writeUTF8FileT inFile text =
  BS.writeFile inFile (TE.encodeUtf8 text)
