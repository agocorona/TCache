{-# LANGUAGE DeriveDataTypeable, ForeignFunctionInterface #-}
module Main where
-- MODE=write K=<k>: builds the 60-object graph and kills itself (SIGKILL) just before the k-th file is written.
-- MODE=check: every file that is on disk must parse and every object it refers to must be on disk too.
-- MODE=cycle: two objects that refer to each other: syncCache must finish and write both.
import Data.TCache
import Data.TCache.Defs
import Data.TCache.DefaultPersistence
import Data.Typeable
import Data.IORef
import qualified Data.ByteString.Lazy.Char8 as B
import System.Directory
import System.Environment
import System.Exit
import Control.Monad
import Foreign.C.Types

foreign import ccall "kill" c_kill :: CInt -> CInt -> IO CInt
foreign import ccall "getpid" c_getpid :: IO CInt

data Item = Item { nm :: String, refs :: [DBRef Item] } deriving (Show, Read, Typeable)
instance Indexable Item where key = nm
instance Serializable Item where
  serialize = B.pack . show
  deserialize = read . B.unpack

n :: Int
n = 60
name i = "k" ++ show ((i * 37) `mod` 101)
deps i = [j | j <- [(i * 3) `mod` n, (i * 7) `mod` n, i - 1], j >= 0, j < i]
ref i = getDBRef (name i) :: DBRef Item

main = do
  mode <- getEnv "MODE"
  case mode of
    "write" -> do
      k <- read <$> getEnv "K"
      count <- newIORef (0 :: Int)
      setDefaultPersist filePersist { write = \key s -> do
          c <- atomicModifyIORef' count (\c -> (c + 1, c + 1))
          when (c == k) $ c_getpid >>= \p -> c_kill p 9 >> return ()
          write filePersist key s }
      atomically $ forM_ (reverse [0 .. n - 1]) $ \i -> writeDBRef (ref i) (Item (name i) (map ref (deps i)))
      syncCache
      putStrLn "finished"
    "check" -> do
      ex <- doesDirectoryExist ".tcachedata"
      fs <- if ex then listDirectory ".tcachedata" else return []
      let tmps = [f | f <- fs, take 4 (reverse f) == "pmt."]
      bad <- fmap concat $ forM [f | f <- fs, f `notElem` tmps] $ \f -> do
        s <- readFile (".tcachedata/" ++ f)
        case reads s of
          [(Item _ rs, "")] -> return [f ++ " -> " ++ show r | r <- rs, let DBRef kr _ = r, kr `notElem` fs]
          _ -> return [f ++ " does not parse"]
      putStrLn $ show (length fs - length tmps) ++ " files, " ++ show (length tmps) ++ " tmp, dangling or broken: " ++ show (length bad)
      when (not (null bad)) $ mapM_ putStrLn bad >> exitFailure
    "cycle" -> do
      let a = getDBRef "a" :: DBRef Item; b = getDBRef "b" :: DBRef Item
      atomically $ writeDBRef a (Item "a" [b]) >> writeDBRef b (Item "b" [a])
      syncCache
      ea <- doesFileExist ".tcachedata/a"; eb <- doesFileExist ".tcachedata/b"
      putStrLn $ "cycle: finished, a on disk " ++ show ea ++ ", b on disk " ++ show eb
      when (not (ea && eb)) exitFailure
