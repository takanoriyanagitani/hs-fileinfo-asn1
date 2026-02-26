module Main (main) where

import DerToFileStat (Dirent (..), dirent2der2stdout)

sampleDirent :: Dirent
sampleDirent =
    Dirent
        { direntName = "sample.txt"
        , direntPath = "/path/to/dirent/sample.txt"
        , direntSize = 42
        , direntModified = 299792458
        }

sample2der2stdout :: IO ()
sample2der2stdout = dirent2der2stdout sampleDirent

main :: IO ()
main = sample2der2stdout
