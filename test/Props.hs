{-# OPTIONS_GHC -Wno-orphans #-}
-- | Random payments, random trouble: the same rules must hold every time.
module Main (main) where

import Control.Monad
import Data.Either (isLeft, isRight)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import System.Exit
import Test.QuickCheck
import Flow
import Payment
import qualified Router as R

instance Arbitrary Answer where arbitrary = elements [NotDebited, Debited]

newtype Story = Story (Paise, [Fact]) deriving Show
instance Arbitrary Story where
  arbitrary = do
    a <- choose (1, 1000000)
    n <- choose (0, 4)
    tried <- forM [1 .. n] $ \i -> Tried i <$> elements ["axis", "icici", "sbi"]
    said <- concat <$> forM [1 .. n] (\i -> resize 3 (listOf (Answered i <$> elements [NotDebited, Debited])))
    rest <- sublistOf [AuthPassed, Expired]
    -- money can only have been returned where the engine would really have returned it
    sent <- sublistOf (map Returned (owedBack (rewind a (tried ++ said ++ rest))))
    pure (Story (a, tried ++ said ++ rest ++ sent))

flowFor :: Int -> Flow
flowFor t = either error id (checkFlow (Rules 500000 ["axis", "icici", "sbi"] t))

-- | Let the bank answer truthfully until the engine has nothing left to do.
finish :: Flow -> [Answer] -> Payment -> (Payment, [Action])
finish f = go (60 :: Int)
  where
    go 0 _ p = (p, [])
    go i truth p = case next f p of
      Rest -> (p, [])
      act -> let (p', truth') = obey act truth p; (q, as) = go (i - 1) truth' p' in (q, act : as)
    obey AskCustomer t p = (learn AuthPassed p, t)
    obey (Send n gs) t p = answer n t (learn (Tried n (head gs)) p)
    obey (AskBank n _) t p = answer n t p
    obey (GiveBack n _) t p = (learn (Returned n) p, t)
    obey (PayRefund r _ _) t p = (learn (RefundDone r) p, t)
    obey Rest t p = (p, t)
    answer n (x : xs) p = (learn (Answered n x) p, xs)
    answer n [] p = (learn (Answered n NotDebited) p, [])

props :: [(String, Property)]
props =
  [ ("messages in any order give the same payment", property $ \(Story (a, fs)) ->
      forAll (shuffle fs) $ \gs -> rewind a gs === rewind a fs)
  , ("repeated messages change nothing", property $ \(Story (a, fs)) ->
      rewind a (fs ++ fs) === rewind a fs)
  , ("a failure message never undoes a debit", property $ \(Story (a, fs)) ->
      let p = rewind a fs in debits (foldr (\n -> learn (Answered n NotDebited)) p (debits p)) === debits p)
  , ("the customer ends up paying once or not at all", property $ \(Story (a, fs)) t ->
      let (p, _) = finish (flowFor 3) t (rewind a fs)
          net = a * (length (debits p) - length [() | Returned n <- S.toList (facts p), n `elem` debits p])
      in (net === kept p) .&&. (kept p === 0 .||. kept p === a))
  , ("no new charge while an answer is missing", property $ \(Story (a, fs)) ->
      let p = rewind a fs in case next (flowFor 5) p of
        Send _ _ -> M.keysSet (tries p) === M.keysSet (answers p) .&&. debits p === []
        _ -> property True)
  , ("never more tries than the flow allows", property $ \(Positive a) t ->
      let (p, _) = finish (flowFor 2) t (new a) in property (M.size (tries p) <= 2))
  , ("large payments ask the customer first", property $ \(Positive a) ->
      next (flowFor 3) (new (500000 + a)) === AskCustomer)
  , ("refunds never pass what was paid", property $ \(Positive a) rs ->
      let paid = rewind a [Tried 1 "axis", Answered 1 Debited]
          p = foldl (\q (i, r) -> either (const q) id (askRefund (show (i :: Int)) r q)) paid (zip [1 ..] rs)
      in kept p >= 0 .&&. sum (refunds p) <= a)
  , ("the same refund id twice pays once", property $ \(Positive a) ->
      let paid = rewind a [Tried 1 "axis", Answered 1 Debited]
      in (askRefund "r" a paid >>= askRefund "r" a) === askRefund "r" a paid)
  , ("broken flows are refused", property $ \n ->
      isLeft (checkFlow (Rules 0 [] 1)) && isRight (checkFlow (Rules 0 ["axis"] n)) == (n >= 1 && n <= 5))
  , ("saved facts read back the same", property $ \(Story (a, fs)) ->
      map (read . show) fs === fs .&&. a > 0)
  , ("a failing gateway is rested, a good one is chosen", once $
      let sick = foldr (\_ r -> R.record "axis" False r) R.empty [1 .. 12 :: Int]
          (g, _) = R.choose [] ["axis", "icici"] sick
      in g === "icici" .&&. property (R.resting sick "axis"))
  , ("a rested gateway gets another chance", once $
      let sick = foldr (\_ r -> R.record "axis" False r) R.empty [1 .. 12 :: Int]
          later = iterate (snd . R.choose [] ["icici"]) sick !! 400
      in property (not (R.resting later "axis")))
  ]

main :: IO ()
main = do
  rs <- forM props $ \(name, p) -> do
    putStrLn name
    isSuccess <$> quickCheckWithResult stdArgs { maxSuccess = 10000 } p
  putStrLn (show (length (filter id rs)) ++ " of " ++ show (length rs) ++ " rules held")
  unless (and rs) exitFailure
