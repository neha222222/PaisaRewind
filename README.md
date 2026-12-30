# PaisaRewind

A payment engine in Haskell. A payment is a **set of facts**, and its status is worked out from them. Sets ignore order and repeats, so late, doubled or shuffled bank messages do no harm. It uses a pretend bank: no real money moves.

## How it works
- `Payment.hs`: facts, status, and which debits must be sent back. Pure functions.
- `Flow.hs`: `next flow payment` says what to do now. The flow is a JSON file, checked before it runs.
- `Router.hs`: picks the gateway that is working best and rests one that is failing.
- `Engine.hs`: does the work. Every fact is on disk before the engine acts on it, so a restart replays the log and carries on.
- **No answer from a bank** never means "charge again". The engine asks about that same attempt until it knows.

## Run it
```bash
sudo apt install ghc libghc-quickcheck2-dev libghc-warp-dev libghc-aeson-dev libghc-async-dev libghc-cryptohash-sha256-dev libghc-base16-bytestring-dev
mkdir -p build && ghc --make -isrc -outputdir build test/Props.hs -o build/props && build/props
ghc --make -O2 -threaded -isrc -outputdir build/l app/Load.hs -o build/load && build/load 100000 256 5
ghc --make -threaded -isrc -outputdir build/a app/Main.hs -o build/api
BANK_SECRET=<32+ characters> build/api flows/shop.json payments.log 8080
curl -X POST localhost:8080/payments/order-1 -d '{"amount":45000}'
```

## Results (2-core machine)
| | |
|---|---|
| Rules tested | 13, of which 11 run on 10,000 random cases each |
| Load | 100,000 payments at about 5,100 a second, p99 25 ms, each step saved to disk first |
| Forced stops | 5 (workers cut off mid-payment, engine reopened from its log) |
| Late or repeated bank messages | 99,902 |
| Paid through another gateway after a failure | 7,056 |
| Double debits by the bank | 892, all sent back |
| Payments that differ from the bank's book | 0 |

## Limits
- Pretend bank, one machine, one log file. It does not speak the real UPI protocol.
- The log is never shortened, so opening gets slower as it grows (100,000 payments: about 6 s).
