module DerToFileStat (
    Unixtime,
    str2char,
    char2asn1,
    str2asn1,
    int2asn1,
    Dirent (..),
    dirent2der2stdout,
    stdin2der2dirent2stdout,
) where

import qualified Data.ByteString.Lazy as LBS

import qualified Data.ASN1.Types as AT

import System.IO (hPutStrLn, stderr)

import Data.ASN1.BinaryEncoding (DER (..))
import Data.ASN1.Encoding (decodeASN1, encodeASN1)

type Unixtime = Integer

data Dirent = Dirent
    { direntName :: String
    , direntPath :: String
    , direntSize :: Integer
    , direntModified :: Unixtime
    }
    deriving (Show, Eq)

str2char :: String -> AT.ASN1CharacterString
str2char = AT.asn1CharacterString AT.UTF8

char2asn1 :: AT.ASN1CharacterString -> AT.ASN1
char2asn1 = AT.ASN1String

str2asn1 :: String -> AT.ASN1
str2asn1 = char2asn1 . str2char

int2asn1 :: Integer -> AT.ASN1
int2asn1 = AT.IntVal

startObj :: AT.ASN1
startObj = AT.Start AT.Sequence

endObj :: AT.ASN1
endObj = AT.End AT.Sequence

encodeName :: Dirent -> AT.ASN1
encodeName = str2asn1 . direntName

encodePath :: Dirent -> AT.ASN1
encodePath = str2asn1 . direntPath

encodeSize :: Dirent -> AT.ASN1
encodeSize = int2asn1 . direntSize

encodeModified :: Dirent -> AT.ASN1
encodeModified = int2asn1 . direntModified

dirent2asn1 :: Dirent -> [AT.ASN1]
dirent2asn1 ent =
    [ startObj
    , encodeName ent
    , encodePath ent
    , encodeSize ent
    , encodeModified ent
    , endObj
    ]

asn1toDER :: [AT.ASN1] -> LBS.ByteString
asn1toDER = encodeASN1 DER

der2stdout :: LBS.ByteString -> IO ()
der2stdout = LBS.putStr

dirent2der :: Dirent -> LBS.ByteString
dirent2der = asn1toDER . dirent2asn1

dirent2der2stdout :: Dirent -> IO ()
dirent2der2stdout ent = do
    let der :: LBS.ByteString = dirent2der ent
    der2stdout der

asn2name :: AT.ASN1 -> Either String String
asn2name (AT.ASN1String name) = Right (show name)
asn2name _ = Left "invalid name got"

asn2path :: AT.ASN1 -> Either String String
asn2path (AT.ASN1String path) = Right (show path)
asn2path _ = Left "invalid path got"

asn2size :: AT.ASN1 -> Either String Integer
asn2size (AT.IntVal size) = Right size
asn2size _ = Left "invalid size got"

asn2time :: AT.ASN1 -> Either String Integer
asn2time (AT.IntVal time) = Right time
asn2time _ = Left "invalid unixtime got"

asn2start :: AT.ASN1 -> Either String ()
asn2start (AT.Start AT.Sequence) = Right ()
asn2start _ = Left "invalid start of the sequence got"

asn2end :: AT.ASN1 -> Either String ()
asn2end (AT.End AT.Sequence) = Right ()
asn2end _ = Left "invalid end of the sequence got"

asn2dirent :: [AT.ASN1] -> Either String Dirent
asn2dirent [start, name, path, size, modified, end] = do
    _ <- asn2start start

    ename :: String <- asn2name name
    epath :: String <- asn2path path
    esize :: Integer <- asn2size size
    etime :: Integer <- asn2time modified

    _ <- asn2end end

    Right
        ( Dirent
            { direntName = ename
            , direntPath = epath
            , direntSize = esize
            , direntModified = etime
            }
        )
asn2dirent _ = Left "Unexpected number of asn1 items"

bytes2asn1 :: LBS.ByteString -> Either String [AT.ASN1]
bytes2asn1 bytes = case decodeASN1 DER bytes of
    Left err -> Left $ "Unable to parse the der bytes: " ++ show err
    Right toks -> Right toks

der2dirent :: LBS.ByteString -> Either String Dirent
der2dirent bytes = do
    rtoks :: [AT.ASN1] <- bytes2asn1 bytes
    asn2dirent rtoks

stdin2bytes :: IO LBS.ByteString
stdin2bytes = LBS.getContents

stdin2der2dirent :: IO (Either String Dirent)
stdin2der2dirent = do
    der :: LBS.ByteString <- stdin2bytes
    let rslt :: Either String Dirent = der2dirent der
    return rslt

dirent2stdout :: Dirent -> IO ()
dirent2stdout = print

printResult :: Either String Dirent -> IO ()
printResult (Right ent) = dirent2stdout ent
printResult (Left emsg) = hPutStrLn stderr emsg

stdin2der2dirent2stdout :: IO ()
stdin2der2dirent2stdout = do
    rslt :: Either String Dirent <- stdin2der2dirent
    printResult rslt
