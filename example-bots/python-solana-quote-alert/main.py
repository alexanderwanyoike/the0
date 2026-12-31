"""Alert when a SOL swap preview reaches a minimum USDC output."""

import json
import re
from datetime import UTC, datetime
from decimal import Decimal
from urllib.request import Request, urlopen

from the0 import error, metric, parse, state, success

SOL = "So11111111111111111111111111111111111111112"
USDC = "EPjFWdd5AufqSSqeM2qN1xzybapC8G4wEGGkZwyTDt1v"
QUOTE_URL = "https://www.bitpont.com/api/v1/agent/swap/network-quote"
PAIR_PATH = "/swap/sol/usdc/"
SLIPPAGE_BPS = 50


def quantity(value, decimals):
    """Keep the caller's decimal precision until converting to token units."""
    if not isinstance(value, str) or not re.fullmatch(
        rf"[0-9]{{1,10}}(\.[0-9]{{1,{decimals}}})?", value
    ):
        raise ValueError("Invalid token quantity")
    result = Decimal(value)
    if result <= 0:
        raise ValueError("Quantity must be positive")
    return result


def quote_minimum(sell_sol):
    payload = {
        "network": "solana",
        "from": SOL,
        "to": USDC,
        "amount": format(sell_sol, "f"),
        "slippageBps": SLIPPAGE_BPS,
    }
    request = Request(
        QUOTE_URL,
        data=json.dumps(payload).encode(),
        headers={
            "Content-Type": "application/json",
            "User-Agent": "the0-solana-quote-alert/1.0",
        },
    )
    with urlopen(request, timeout=15) as response:
        result = json.load(response)
    data = result["data"]
    quote = data["quote"]
    if (
        result["state"] != "available"
        or data["workspace"] != PAIR_PATH
        or quote["submitted"] is not False
        or (quote["inputMint"], quote["outputMint"]) != (SOL, USDC)
        or quote["amount"] != str(int(sell_sol * 10**9))
        or quote["slippageBps"] != SLIPPAGE_BPS
        or not re.fullmatch(r"[1-9][0-9]{0,19}", quote["minOut"])
        or int(quote["minOut"]) > int(quote["outAmount"])
    ):
        raise ValueError("No matching quote")
    return Decimal(quote["minOut"]).scaleb(-6)


def main(bot_id: str | None = None, config: dict | None = None):
    if bot_id is None or config is None:
        bot_id, config = parse()
    try:
        sell = quantity(config["sell_sol"], 9)
        target = quantity(config["target_usdc"], 6)
    except (ValueError, KeyError, TypeError):
        error("Use positive decimal strings for sell_sol and target_usdc.")
        return

    try:
        minimum = quote_minimum(sell)
    except (OSError, ValueError, KeyError, TypeError):
        error("No matching SOL to USDC preview. The previous observation is unchanged.")
        return

    watch = {"sell_sol": f"{sell:.9f}", "target_usdc": f"{target:.6f}"}
    previous = state.get("latest", {})
    already_above = previous.get("met") and all(
        previous.get(key) == value for key, value in watch.items()
    )
    observation = {
        **watch,
        "minimum_usdc": f"{minimum:.6f}",
        "met": minimum >= target,
        "observed_at": datetime.now(UTC).isoformat(),
        "review_url": f"https://www.bitpont.com{PAIR_PATH}#swap-workspace",
    }
    state.set("latest", observation)
    if observation["met"] and not already_above:
        metric("alert", observation.copy())
    success("SOL to USDC preview recorded", observation)


if __name__ == "__main__":
    main()
