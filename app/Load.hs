{-# LANGUAGE LambdaCase #-}
-- | Real threads, a misbehaving bank, a gateway outage and sudden stops.
-- At the end the engine's answer is compared with the bank's own book.
module Main (main) where

import Control.Concurrent
import Control.Concurrent.Async
import Control.Monad
import Data.IORef
import Data.List (sort)
import qualified Data.Map.Strict as M
import Data.Time.Clock
import System.Directory
import System.Environment
import System.Exit
import Engine
import FakeBank
import Flow
import Payment

main :: IO ()
main = do
  args <- getArgs
  let (total, workers, stops) = case map read args of
        [a, b, c] -> (a, b, c)
        _         -> (100000, 256, 5) :: (Int, Int, Int)
      file = "load.log"
      gs = ["axis", "icici", "sbi"]
      f = either error id (checkFlow (Rules 500000 gs 3))
      key i = "order-" ++ show i
      cost i = 100 + (i * 7919) `mod` 700000
  there <- doesFileExist file
  when there (removeFile file)
  fake <- newFake
  times <- newIORef []
  done <- newIORef (0 :: Int)
  begin <- getCurrentTime
  let run i = do
        let from = i * total `div` (stops + 1); to = (i + 1) * total `div` (stops + 1)
        e <- open file f (bankOf fake)
        next' <- newIORef from
        let work = do
              n <- atomicModifyIORef' next' (\x -> (x + 1, x))
              when (n < to) $ do
                when (n == total `div` 3) $ setMood fake "axis" Down
                when (n == total * 2 `div` 3) $ setMood fake "axis" Fine
                t0 <- getCurrentTime
                _ <- pay e (key n) (cost n)
                _ <- pay e (key n) (cost n)            -- the shop's app sends it twice
                void (step' e (key n))
                t1 <- getCurrentTime
                atomicModifyIORef' times (\ts -> (realToFrac (diffUTCTime t1 t0) : ts, ()))
                atomicModifyIORef' done (\x -> (x + 1, ()))
                work
            step' e' k = step e' k >>= \m -> when m (void (step' e' k))
        pool <- mapM (const (async work)) [1 .. workers]
        if i < stops
          then do                                       -- pull the plug while work is in flight
            let watch = readIORef next' >>= \n -> unless (n >= to - workers) (threadDelay 2000 >> watch)
            watch
            mapM_ cancel pool
            close e
          else mapM_ wait pool >> close e
  mapM_ run [0 .. stops]
  spent <- (`diffUTCTime` begin) <$> getCurrentTime
  -- Come back up from the log alone, take the late messages, and finish everything.
  t0 <- getCurrentTime
  e <- open file f (bankOf fake)
  ps <- everyone e
  back <- (`diffUTCTime` t0) <$> getCurrentTime
  mapM_ (\i -> pay e (key i) (cost i)) [0 .. total - 1]
  let settleAll = mapConcurrently_ (\c -> forM_ [c, c + 64 .. total - 1] (settle e . key)) [0 .. 63]
      -- Banks may send corrections because of what we just did, so go on until the post is empty.
      deliver (seen, bad) = late fake >>= \case
        [] -> pure (seen, bad)
        ms -> do
          rs <- forM (reverse ms ++ ms) (\(k, n', a) -> tell e k n' a)
          settleAll
          deliver (seen + length rs, bad + length [() | Left _ <- rs]) :: IO (Int, Int)
  settleAll
  before <- deliver (0, 0)
  forM_ [0, 10 .. total - 1] $ \i -> find e (key i) >>= mapM_ (\p -> when (kept p > 1) (void (refund e (key i) "r1" (kept p `div` 2))))
  settleAll
  (msgs, bad) <- deliver before
  final <- everyone e
  book <- bookOf fake
  extra <- extraDebits fake
  close e
  let wrong = [k | (k, p) <- M.toList final, kept p /= M.findWithDefault 0 k book]
      strangers = M.keys (book `M.difference` final)
      stuck = length [() | p <- M.elems final, next f p /= Rest]
      count q = length (filter q (M.elems final))
      isPaid p = case status p of Paid _ -> True; _ -> False
      rescued = count (\p -> isPaid p && M.size (tries p) > 1)
  ts <- sort <$> readIORef times
  n <- readIORef done
  size <- getFileSize file
  let at q = (ts !! min (length ts - 1) (floor (q * fromIntegral (length ts) :: Double))) * 1000 :: Double
  putStrLn $ "payments            " ++ show (M.size final) ++ " (finished before a stop: " ++ show n ++ ")"
  putStrLn $ "per second          " ++ show (round (fromIntegral n / realToFrac spent :: Double) :: Int)
  putStrLn $ "p50 / p99 ms        " ++ show (at 0.5) ++ " / " ++ show (at 0.99)
  putStrLn $ "sudden stops        " ++ show stops
  putStrLn $ "read back from log  " ++ show (M.size ps) ++ " payments in " ++ show back ++ ", log " ++ show (size `div` 1048576) ++ " MB"
  putStrLn $ "bank messages       " ++ show msgs ++ " late or repeated, " ++ show bad ++ " refused"
  putStrLn $ "paid                " ++ show (count isPaid) ++ ", rescued by a second gateway " ++ show rescued
  putStrLn $ "double debits       " ++ show extra ++ " by the bank, all sent back"
  putStrLn $ "differs from bank   " ++ show (length wrong) ++ ", unknown to us " ++ show (length strangers) ++ ", unfinished " ++ show stuck
  unless (null wrong && null strangers && stuck == 0 && M.size final == total) exitFailure
