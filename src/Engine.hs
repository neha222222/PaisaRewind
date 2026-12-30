{-# LANGUAGE LambdaCase #-}
-- | Runs payments. Every fact reaches the disk before the engine acts on it.
module Engine
  ( Engine, Bank(..), Key, open, close, pay, tell, refund, step, settle, find, everyone, health ) where

import Control.Concurrent.Async
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import qualified Data.ByteString.Char8 as B
import qualified Data.Map.Strict as M
import System.Directory (doesFileExist)
import System.Posix.Files (setFileSize)
import System.Posix.IO (OpenMode(..), OpenFileFlags(..), defaultFileFlags, openFd, closeFd)
import System.Posix.IO (fdWriteBuf)
import qualified Data.ByteString.Unsafe as U
import Foreign.Ptr (castPtr)
import System.Posix.Unistd (fileSynchroniseDataOnly)
import Text.Read (readMaybe)
import Flow
import Payment
import qualified Router as R

type Key = String  -- ^ merchant's order id: one order, one payment

-- | The only things the engine needs from the outside world.
data Bank = Bank
  { send     :: Gateway -> Key -> Attempt -> Paise -> IO (Maybe Answer)  -- ^ Nothing: no answer came
  , ask      :: Gateway -> Key -> Attempt -> IO (Maybe Answer)
  , giveBack :: Gateway -> Key -> String -> Paise -> IO Bool             -- ^ safe to repeat
  , approve  :: Key -> IO Bool
  }

data Engine = Engine
  { flow     :: Flow
  , bank     :: Bank
  , payments :: TVar (M.Map Key (TVar Payment))
  , router   :: TVar R.Router
  , outbox   :: TBQueue (B.ByteString, TMVar ())
  , writer   :: Async ()
  }

data Line = Start Key Paise | Learnt Key Fact deriving (Show, Read)

open :: FilePath -> Flow -> Bank -> IO Engine
open path f b = do
  saved <- load path
  ps <- newTVarIO =<< traverse newTVarIO saved
  q <- newTBQueueIO 4096
  w <- async (writeLoop path q)
  link w
  r <- newTVarIO R.empty
  pure (Engine f b ps r q w)

-- | Replays the log. A half-written last line is cut off: nothing was done because of it.
load :: FilePath -> IO (M.Map Key Payment)
load path = doesFileExist path >>= \case
  False -> pure M.empty
  True -> do
    raw <- B.readFile path
    let whole = B.take (maybe 0 (+ 1) (B.elemIndexEnd '\n' raw)) raw
    when (B.length whole < B.length raw) $ setFileSize path (fromIntegral (B.length whole))
    foldM add M.empty (B.lines whole)
  where
    add m l = case readMaybe (B.unpack l) of
      Just (Start k a)  -> pure (M.insertWith (\_ old -> old) k (new a) m)
      Just (Learnt k x) -> pure (M.adjust (learn x) k m)
      Nothing           -> throwIO (userError ("damaged log line: " ++ take 80 (B.unpack l)))

-- | One writer gathers whatever is waiting and saves it with a single disk sync.
writeLoop :: FilePath -> TBQueue (B.ByteString, TMVar ()) -> IO ()
writeLoop path q = bracket (openFd path WriteOnly (Just 0o600) defaultFileFlags { append = True }) closeFd $ \fd ->
  forever $ do
    batch <- atomically ((:) <$> readTBQueue q <*> flushTBQueue q)
    writeAll fd (B.concat (map fst batch))
    fileSynchroniseDataOnly fd
    atomically (mapM_ ((`putTMVar` ()) . snd) batch)
  where writeAll fd s = unless (B.null s) $ U.unsafeUseAsCStringLen s (\(p, n) -> fdWriteBuf fd (castPtr p) (fromIntegral n)) >>= \n -> writeAll fd (B.drop (fromIntegral n) s)

close :: Engine -> IO ()
close = cancel . writer

-- | Queue a line in the same transaction that changes memory, so log order matches.
save :: Engine -> Line -> STM (STM ())
save e l = do
  done <- newEmptyTMVar
  writeTBQueue (outbox e) (B.pack (shows l "\n"), done)
  pure (readTMVar done)

pay :: Engine -> Key -> Paise -> IO (Either String Payment)
pay _ _ a | a <= 0 = pure (Left "amount must be above zero")
pay e k a = join . atomically $ M.lookup k <$> readTVar (payments e) >>= \case
  Just v -> do
    p <- readTVar v
    pure (pure (if amount p == a then Right p else Left "this order already has a different amount"))
  Nothing -> do
    v <- newTVar (new a)
    modifyTVar' (payments e) (M.insert k v)
    wait' <- save e (Start k a)
    pure (Right (new a) <$ atomically wait')

find :: Engine -> Key -> IO (Maybe Payment)
find e k = readTVarIO (payments e) >>= traverse readTVarIO . M.lookup k

everyone :: Engine -> IO (M.Map Key Payment)
everyone e = readTVarIO (payments e) >>= traverse readTVarIO

health :: Engine -> [Gateway] -> IO [(Gateway, Double, Bool)]
health e gs = (\r -> [(g, R.rate r g, R.resting r g) | g <- gs]) <$> readTVarIO (router e)

-- | Add facts chosen from the payment as it is now. Returns once they are on disk.
update :: Engine -> Key -> (Payment -> Either String [Fact]) -> IO (Either String Payment)
update e k choose = join . atomically $ M.lookup k <$> readTVar (payments e) >>= \case
  Nothing -> pure (pure (Left "no such payment"))
  Just v -> do
    p <- readTVar v
    case choose p of
      Left why -> pure (pure (Left why))
      Right fs -> do
        let fresh = filter (not . has p) fs
            p' = foldr learn p fresh
        writeTVar v p'
        waits <- mapM (save e . Learnt k) fresh
        pure (Right p' <$ atomically (sequence_ waits))

-- | A message from a bank. Messages about attempts we never made are refused.
tell :: Engine -> Key -> Attempt -> Answer -> IO (Either String Payment)
tell e k n a = update e k $ \p ->
  if M.member n (tries p) then Right [Answered n a] else Left "no such attempt"

refund :: Engine -> Key -> RefundId -> Paise -> IO (Either String Payment)
refund e k r a = update e k (fmap (const [RefundAsked r a]) . askRefund r a)

-- | Do the next thing for one payment. True if there may be more to do.
step :: Engine -> Key -> IO Bool
step e k = find e k >>= \case
  Nothing -> pure False
  Just p -> case next (flow e) p of
    Rest -> pure False
    AskCustomer -> do
      ok <- approve (bank e) k
      True <$ note [if ok then AuthPassed else AuthRefused]
    Send n names -> do
      claimed <- claim n names
      case claimed of
        Nothing -> pure True
        Just g -> do
          reply <- send (bank e) g k n (amount p)
          forM_ reply $ \a -> scored g a >> note [Answered n a]
          when (reply == Nothing) $ atomically (modifyTVar' (router e) (R.record g False))
          pure (reply /= Nothing)
    AskBank n g -> ask (bank e) g k n >>= \case
      Nothing -> pure False
      Just a  -> True <$ note [Answered n a]
    GiveBack n g -> giveBack (bank e) g k ("debit-" ++ show n) (amount p) >>= \ok ->
      ok <$ when ok (note [Returned n])
    PayRefund r a g -> giveBack (bank e) g k r a >>= \ok ->
      ok <$ when ok (note [RefundDone r])
  where
    note fs = void (update e k (const (Right fs)))
    scored g a = atomically (modifyTVar' (router e) (R.record g (a == Debited)))
    -- Pick a gateway and write the attempt down first; two workers cannot both win it.
    claim n names = do
      r <- atomically $ do
        m <- readTVar (payments e)
        case M.lookup k m of
          Nothing -> pure Nothing
          Just v -> do
            p <- readTVar v
            case next (flow e) p of
              Send n' _ | n' == n -> do
                rt <- readTVar (router e)
                let (g, rt') = R.choose (M.elems (tries p)) names rt
                writeTVar (router e) rt'
                writeTVar v (learn (Tried n g) p)
                w <- save e (Learnt k (Tried n g))
                pure (Just (g, w))
              _ -> pure Nothing
      forM r $ \(g, w) -> g <$ atomically w

-- | Keep stepping until there is nothing left to do now.
settle :: Engine -> Key -> IO ()
settle e k = step e k >>= \more -> when more (settle e k)
