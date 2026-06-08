-- | Generate a single cabal package whose N modules are wired together as a
-- binary tree: module i depends on its two children (indices 2i and 2i+1), each
-- non-leaf defining f :: Int as the sum of its children's f, and each leaf as
-- its own index. The package source is dropped in a fresh temp directory and
-- the directory path is printed on stdout, so you can drive cabal commands at
-- it:
--
--    preproc-bench=$(cabal list-bin .)
--    dir=$($preproc-bench -- 120)
--    time cabal --project-dir=$dir repl preproc-bench-tree \
--        --repl-options=-e --repl-options='()'
--
-- By default modules have flat names (M1, M2, ...). Pass --hierarchical to
-- name them hierarchically instead, mirroring the dependency tree as Haskell
-- module hierarchy (M, M.L, M.R, M.L.L, M.L.R, ...).

module Main where

import Control.Monad (forM_, when)
import Data.List (intercalate)
import System.Directory
    ( createDirectoryIfMissing
    , doesDirectoryExist
    , getTemporaryDirectory
    , removePathForcibly
    )
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath ((<.>), (</>), joinPath, takeDirectory)
import Text.Read (readMaybe)

data Mode = Flat | Hierarchical
    deriving (Show, Eq)

main :: IO ()
main = do
    args <- getArgs
    (mode, n) <- case args of
        [s]                      | Just k <- readMaybe s, k >= 1 -> pure (Flat,         k)
        ["--hierarchical", s]    | Just k <- readMaybe s, k >= 1 -> pure (Hierarchical, k)
        [s, "--hierarchical"]    | Just k <- readMaybe s, k >= 1 -> pure (Hierarchical, k)
        _ -> die "usage: preproc-bench [--hierarchical] N    (N >= 1, number of modules)"

    tmpRoot <- (</> "cabal-preproc-bench") <$> getTemporaryDirectory
    let root = tmpRoot </> (modeTag mode ++ "n" ++ show n)
    exists <- doesDirectoryExist root
    when exists $ removePathForcibly root
    createDirectoryIfMissing True root

    writeFile (root </> "cabal.project")            projectFile
    writeFile (root </> "preproc-bench-tree.cabal") (cabalFile mode n)
    forM_ [1 .. n] $ \i -> do
        let dst = root </> modulePath mode i
        createDirectoryIfMissing True (takeDirectory dst)
        writeFile dst (moduleSource mode n i)

    putStrLn root

modeTag :: Mode -> String
modeTag Flat         = "flat-"
modeTag Hierarchical = "hier-"

projectFile :: String
projectFile = unlines
    [ "optimization: 0"
    , "packages: ."
    ]

cabalFile :: Mode -> Int -> String
cabalFile mode n = unlines $
    [ "cabal-version: 3.4"
    , "name:          preproc-bench-tree"
    , "version:       0"
    , "build-type:    Simple"
    , ""
    , "library"
    , "    default-language: GHC2024"
    , "    build-depends:    base"
    , "    exposed-modules:"
    ] ++ map (\i -> "        " ++ moduleName mode i) [1 .. n]

childrenOf :: Int -> Int -> [Int]
childrenOf n i = filter (<= n) [2 * i, 2 * i + 1]

moduleName :: Mode -> Int -> String
moduleName Flat         i = "M" ++ show i
moduleName Hierarchical i = intercalate "." ("M" : pathParts i)

modulePath :: Mode -> Int -> FilePath
modulePath Flat         i = "M" ++ show i <.> "hs"
modulePath Hierarchical i = joinPath ("M" : pathParts i) <.> "hs"

-- | Each tree-index has a path from the root expressed as L/R steps;
-- node i's path is the binary representation of i with the leading 1 dropped.
pathParts :: Int -> [String]
pathParts = map step . drop 1 . binBits
  where
    step b   = if b then "R" else "L"
    binBits 0 = []
    binBits k = binBits (k `div` 2) ++ [k `mod` 2 == 1]

moduleSource :: Mode -> Int -> Int -> String
moduleSource mode n i = unlines $
    ("module " ++ moduleName mode i ++ " where")
        : ""
        : importLines
        ++ [ "f :: Int", "f = " ++ body ]
  where
    cs = childrenOf n i
    importLines
        | null cs   = []
        | otherwise = [ "import qualified " ++ moduleName mode c | c <- cs ] ++ [""]
    body
        | null cs   = show i
        | otherwise = intercalate " + " [ moduleName mode c ++ ".f" | c <- cs ]
