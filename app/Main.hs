{-# LANGUAGE OverloadedStrings #-}
-- | A small HTTP API. The merchant's flow comes from a JSON file.
module Main (main) where

import Control.Concurrent
import Control.Monad
import Crypto.Hash.SHA256 (hmac)
import Data.Aeson
import Data.Aeson.Types (parseMaybe)
import qualified Data.Aeson.Key as K
import Data.Bits (xor, (.|.))
import qualified Data.ByteString as B
import qualified Data.ByteString.Base16 as Hex
import qualified Data.ByteString.Char8 as C
import qualified Data.ByteString.Lazy as L
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Network.HTTP.Types
import Network.Wai
import Network.Wai.Handler.Warp (runSettings, setHost, setPort, defaultSettings)
import System.Environment
import System.Exit
import Engine
import FakeBank
import Flow
import Payment

main :: IO ()
main = do
  [flowFile, logFile, port] <- getArgs
  secret <- C.pack <$> getEnv "BANK_SECRET"
  when (B.length secret < 32) $ die "BANK_SECRET needs at least 32 characters"
  f <- either die pure . (>>= checkFlow) =<< eitherDecodeFileStrict flowFile
  fake <- newFake
  e <- open logFile f (bankOf fake)
  everyone e >>= mapM_ (forkIO . settle e) . M.keys   -- pick up unfinished work
  let sets = setHost "127.0.0.1" (setPort (read port) defaultSettings)
  runSettings sets (app secret e)

app :: B.ByteString -> Engine -> Application
app secret e req reply = do
  body <- readBody
  case (requestMethod req, map T.unpack (pathInfo req), body) of
    (_, _, Nothing) -> say status413 (String "body too large")
    ("POST", ["payments", k], Just b) | okKey k, Just a <- field "amount" b -> pay e k a >>= \r -> do
      either (const (pure ())) (const (void (forkIO (settle e k)))) r
      answer status202 r
    ("POST", ["payments", k, "refunds", r], Just b) | okKey k, okKey r, Just a <- field "amount" b -> do
      x <- refund e k r a
      either (const (pure ())) (const (void (forkIO (settle e k)))) x
      answer status202 x
    ("GET", ["payments", k], _) -> find e k >>= maybe (say status404 (String "no such payment")) (say status200 . view)
    ("POST", ["bank"], Just b)
      | not (signed b) -> say status401 (String "bad signature")
      | Just (k, n, d) <- (,,) <$> field "payment" b <*> field "attempt" b <*> field "debited" b -> do
          x <- tell e k n (if d then Debited else NotDebited)
          either (const (pure ())) (const (void (forkIO (settle e k)))) x
          answer status200 x
    _ -> say status400 (String "bad request")
  where
    say s v = reply (responseLBS s [(hContentType, "application/json")] (encode v))
    answer s = either (say status409 . String . T.pack) (say s . view)
    okKey k = not (null k) && length k <= 64 && all (`elem` (['a'..'z'] ++ ['A'..'Z'] ++ ['0'..'9'] ++ "-_")) k
    field :: FromJSON a => K.Key -> L.ByteString -> Maybe a
    field name b = decode b >>= parseMaybe (withObject "body" (.: name))
    signed b = maybe False (same (Hex.encode (hmac secret (L.toStrict b)))) (lookup "X-Signature" (requestHeaders req))
    same x y = B.length x == B.length y && B.foldl' (.|.) 0 (B.pack (B.zipWith xor x y)) == 0
    readBody = go (0 :: Int) []
      where go n cs = do
              c <- getRequestBodyChunk req
              let n' = n + B.length c
              if B.null c then pure (Just (L.fromChunks (reverse cs)))
                else if n' > 4096 then pure Nothing else go n' (c : cs)
    view p = object [ "amount" .= amount p, "status" .= show (status p), "kept" .= kept p
                    , "tries" .= [object ["attempt" .= n, "gateway" .= g] | (n, g) <- M.toList (tries p)] ]
