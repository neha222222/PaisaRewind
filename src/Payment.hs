-- | A payment is a set of facts. Its status is worked out from them, never stored.
-- Sets ignore order and repeats, so late, doubled or shuffled bank messages are harmless.
module Payment where

import qualified Data.Map.Strict as M
import qualified Data.Set as S

type Paise = Int
type Gateway = String
type Attempt = Int
type RefundId = String

data Answer = NotDebited | Debited deriving (Eq, Ord, Show, Read, Enum, Bounded)

data Fact
  = AuthPassed
  | AuthRefused
  | Tried Attempt Gateway
  | Answered Attempt Answer
  | Expired
  | Returned Attempt            -- ^ a whole debit sent back to the customer
  | RefundAsked RefundId Paise  -- ^ asked for by the merchant
  | RefundDone RefundId
  deriving (Eq, Ord, Show, Read)

data Payment = Payment { amount :: !Paise, facts :: !(S.Set Fact) } deriving (Eq, Show, Read)

data Status = Open | Waiting Attempt Gateway | Paid Gateway | Refused | Failed | TimedOut
  deriving (Eq, Show)

new :: Paise -> Payment
new a = Payment a S.empty

learn :: Fact -> Payment -> Payment
learn f p = p { facts = S.insert f (facts p) }

rewind :: Paise -> [Fact] -> Payment
rewind = foldr learn . new

tries :: Payment -> M.Map Attempt Gateway
tries p = M.fromList [(n, g) | Tried n g <- S.toList (facts p)]

-- | "Debited" always beats "not debited": money that moved cannot un-move.
answers :: Payment -> M.Map Attempt Answer
answers p = M.fromListWith max [(n, a) | Answered n a <- S.toList (facts p)]

debits :: Payment -> [Attempt]
debits p = M.keys (M.filter (== Debited) (answers p))

has :: Payment -> Fact -> Bool
has p f = S.member f (facts p)

status :: Payment -> Status
status p
  | p `has` Expired = TimedOut
  | n : _ <- debits p, Just g <- M.lookup n (tries p) = Paid g
  | p `has` AuthRefused = Refused
  | (n, g) : _ <- M.toList unanswered = Waiting n g
  | M.null (tries p) = Open
  | otherwise = Failed
  where unanswered = tries p `M.difference` answers p

-- | Debits the customer should not have paid: a second charge, or one that landed after expiry.
owedBack :: Payment -> [Attempt]
owedBack p = [n | n <- extra, not (p `has` Returned n)]
  where extra | p `has` Expired = debits p
              | otherwise = drop 1 (debits p)

refunds :: Payment -> M.Map RefundId Paise
refunds p = M.fromList [(r, a) | RefundAsked r a <- S.toList (facts p)]

-- | What the customer has really paid once every return is done.
kept :: Payment -> Paise
kept p = case status p of
  Paid _ -> amount p - sum (refunds p)
  _      -> 0

askRefund :: RefundId -> Paise -> Payment -> Either String Payment
askRefund r a p
  | Just b <- M.lookup r (refunds p) = if a == b then Right p else Left "refund id already used"
  | a <= 0 = Left "refund must be above zero"
  | a > kept p = Left "refund is larger than what was paid"
  | otherwise = Right (learn (RefundAsked r a) p)
