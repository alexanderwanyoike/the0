# SOL to USDC quote alert

A scheduled Python bot that answers “Would a quote for 0.1 SOL currently give me a minimum of 6 USDC?” The numbers in `config.json` are examples. Set your own sell amount and threshold as decimal strings.

Each run sends one [Bitpont quote request](https://www.bitpont.com/developers/swap-networks/) with the public mint addresses, amount and 50 basis points of slippage. No wallet address, API key or signing permission is needed.

## How the alert works

- Compare the quote's `minOut` (millionths of a USDC) with the **total** target. A spot price or an estimated output above the target can still have a minimum below it.
- Emit an `alert` metric on the first qualifying observation. A dip below the threshold re-arms the alert. Changing either setting starts a new watch.
- Store only the latest valid observation. If a request fails, check `observed_at` before using the previous value. The hourly example can miss changes between checks.
- Read it with `the0 bot query <bot_id> /latest`. Before the first successful run the result is `{}`.

The `review_url` opens [SOL to USDC on Solana](https://www.bitpont.com/swap/sol/usdc/#swap-workspace). Re-enter the amount for a fresh quote and check [fees](https://www.bitpont.com/fees/) and gas. This example never places an order or signs a transaction.

## Try it locally

With Python 3.11 or later, from this directory, install the SDK in a virtual environment and run the offline tests.

```sh
python -m pip install -r requirements.txt
python -m unittest -v test_main
```

For a single live preview without scheduling or writing state, run the following in that environment.

```python
from decimal import Decimal
from main import quote_minimum

print(quote_minimum(Decimal("0.1")))
```
