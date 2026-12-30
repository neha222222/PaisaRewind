-- | Sends payments to the gateway that is working best right now.
module Router (Router, empty, record, choose, rate, resting) where

import Data.List (maximumBy)
import qualified Data.Map.Strict as M
import Data.Ord (comparing)

type Name = String
data Health = Health { recent :: [Bool], restUntil :: !Int }
data Router = Router { clock :: !Int, healths :: !(M.Map Name Health) }

window, enough, restFor :: Int
window = 40; enough = 10; restFor = 400

empty :: Router
empty = Router 0 M.empty

-- | Success rate over the last few payments, starting from a hopeful guess.
rate :: Router -> Name -> Double
rate r g = case M.lookup g (healths r) of
  Nothing -> 0.9
  Just h  -> (0.9 * 4 + fromIntegral (length (filter id (recent h)))) / (4 + fromIntegral (length (recent h)))

resting :: Router -> Name -> Bool
resting r g = maybe False ((> clock r) . restUntil) (M.lookup g (healths r))

record :: Name -> Bool -> Router -> Router
record g ok (Router t m) = Router t (M.insert g h' m)
  where
    Health old till = M.findWithDefault (Health [] 0) g m
    new = take window (ok : old)
    good = length (filter id new)
    h' | length new >= enough && good * 2 < length new = Health [] (t + restFor)  -- unwell: rest, then start clean
       | otherwise = Health new till

-- | Best healthy gateway not already tried. If all are resting, the best of those.
choose :: [Name] -> [Name] -> Router -> (Name, Router)
choose tried names r = (best, r { clock = clock r + 1 })
  where
    pool = orElse (filter (not . resting r) fresh) (orElse fresh names)
    fresh = filter (`notElem` tried) names
    best = maximumBy (comparing (rate r)) (reverse pool)
    orElse xs ys = if null xs then ys else xs
