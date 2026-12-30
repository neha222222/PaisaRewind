{-# LANGUAGE DeriveGeneric, OverloadedStrings #-}
-- | A merchant's payment flow is a small JSON file, checked before it can run.
module Flow (Flow, Rules(..), Action(..), checkFlow, rules, next) where

import Data.Aeson
import qualified Data.Map.Strict as M
import GHC.Generics (Generic)
import Payment

data Rules = Rules
  { askPinAbove :: Paise       -- ^ payments above this need the customer's approval
  , gateways    :: [Gateway]
  , maxTries    :: Int
  } deriving (Eq, Show, Generic)

instance FromJSON Rules
instance ToJSON Rules

-- | Only 'checkFlow' can make one, so a broken flow can never reach a customer.
newtype Flow = Flow { rules :: Rules } deriving (Eq, Show)

checkFlow :: Rules -> Either String Flow
checkFlow r
  | null (gateways r) = Left "a flow needs at least one gateway"
  | maxTries r < 1 || maxTries r > 5 = Left "tries must be between 1 and 5"
  | askPinAbove r < 0 = Left "the approval limit cannot be negative"
  | otherwise = Right (Flow r)

data Action
  = AskCustomer
  | Send Attempt [Gateway]     -- ^ the router picks one of these
  | AskBank Attempt Gateway    -- ^ no answer yet: ask, never charge again
  | GiveBack Attempt Gateway
  | PayRefund RefundId Paise Gateway
  | Rest
  deriving (Eq, Show)

-- | The whole brain: given a flow and a payment, what happens next? No IO, so it is easy to test.
next :: Flow -> Payment -> Action
next (Flow r) p = case (owedBack p, status p) of
  (n : _, _) | Just g <- M.lookup n (tries p) -> GiveBack n g
  (_, Paid g) -> case [(i, a) | (i, a) <- M.toList (refunds p), not (p `has` RefundDone i)] of
    (i, a) : _ -> PayRefund i a g
    []         -> Rest
  (_, Waiting n g) -> AskBank n g
  (_, Open) | amount p > askPinAbove r && not (p `has` AuthPassed) -> AskCustomer
            | otherwise -> Send 1 (gateways r)
  (_, Failed) | M.size (tries p) < maxTries r -> Send (M.size (tries p) + 1) (gateways r)
  _ -> Rest
