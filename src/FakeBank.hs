-- | A bank that misbehaves on purpose, and keeps its own book of who was really charged.
module FakeBank (Fake, Mood(..), newFake, bankOf, setMood, late, bookOf, extraDebits) where

import Control.Concurrent.MVar
import Data.Hashable (hash)
import qualified Data.Map.Strict as M
import Engine
import Payment

data Mood = Fine | Down deriving (Eq, Show)

-- Book entry: attempt -> debited or not; and money given back by id.
type Page = (M.Map Attempt Answer, M.Map String Paise, Paise)
data Fake = Fake { shards :: [(Int, MVar (M.Map Key Page))], moods :: MVar (M.Map Gateway Mood), post :: MVar [(Key, Attempt, Answer)] }

newFake :: IO Fake
newFake = Fake <$> mapM (\i -> (,) i <$> newMVar M.empty) [0 .. 63] <*> newMVar M.empty <*> newMVar []

setMood :: Fake -> Gateway -> Mood -> IO ()
setMood f g m = modifyMVar_ (moods f) (pure . M.insert g m)

roll :: Key -> Attempt -> String -> Int
roll k n s = hash (k, n, s) `mod` 100

shard :: Fake -> Key -> MVar (M.Map Key Page)
shard f k = snd (shards f !! (hash k `mod` 64))

bankOf :: Fake -> Bank
bankOf f = Bank { send = sendIt, ask = askIt, giveBack = back, approve = \k -> pure (roll k 0 "pin" >= 3) }
  where
    sendIt g k n a = do
      mood <- M.findWithDefault Fine g <$> readMVar (moods f)
      let truth | mood == Down = NotDebited
                | roll k n g < 6 = NotDebited
                | otherwise = Debited
          silent = mood == Fine && roll k n "net" < 8
      final <- modifyMVar (shard f k) $ \m -> do
        let (as, bs, _) = M.findWithDefault (M.empty, M.empty, a) k m
            now = M.findWithDefault truth n as
        pure (M.insert k (M.insert n now as, bs, a) m, now)
      -- messages also arrive later, and some arrive twice
      let lied = mood == Fine && final == Debited && roll k n "lie" < 1   -- says "failed", corrects itself later
          copies | roll k n "twice" < 20 = 2
                 | silent || lied = 1
                 | otherwise = 0
      modifyMVar_ (post f) (pure . (replicate copies (k, n, final) ++))
      pure (if silent then Nothing else Just (if lied then NotDebited else final))
    -- Asked about an attempt it never saw, the bank closes it, so it can never be charged later.
    askIt _ k n = modifyMVar (shard f k) $ \m -> do
      let (as, bs, a) = M.findWithDefault (M.empty, M.empty, 0) k m
          now = M.findWithDefault NotDebited n as
      pure (M.insert k (M.insert n now as, bs, a) m, Just now)
    back _ k i a = modifyMVar (shard f k) $ \m ->
      pure (M.adjust (\(as, bs, t) -> (as, M.insert i a bs, t)) k m, True)

late :: Fake -> IO [(Key, Attempt, Answer)]
late f = swapMVar (post f) []

-- | What each customer has really paid, by the bank's own book.
bookOf :: Fake -> IO (M.Map Key Paise)
bookOf f = M.unions <$> mapM (fmap (M.map net) . readMVar . snd) (shards f)
  where net (as, bs, a) = a * M.size (M.filter (== Debited) as) - sum bs

extraDebits :: Fake -> IO Int
extraDebits f = sum <$> mapM (fmap (sum . map more . M.elems) . readMVar . snd) (shards f)
  where more (as, _, _) = max 0 (M.size (M.filter (== Debited) as) - 1)
