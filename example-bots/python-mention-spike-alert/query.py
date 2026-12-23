"""
Mention Spike Alert Query Handlers
==================================
Read-only views of what the last scheduled run saw.

  - CLI: the0 bot query <bot_id> /spikes
  - API: POST /bot/:id/query

Available queries:
  /spikes - Assets that spiked in the last run (optional ?identifier=bitcoin)
  /status - Configuration and a run summary
"""

from the0 import query, state


@query.handler("/spikes")
def get_spikes(req):
    """
    Get the assets that were in a spike when the last run read them.

    Params:
        identifier: Optional asset identifier to filter on, case ignored

    Returns:
        spikes: One entry per spiking asset, with the day, value and baseline
        last_run: When mention data was last read
    """
    spikes = [r for r in state.get("last_results", []) if r.get("status") == "spike"]
    identifier = req.get("identifier")
    if identifier:
        spikes = [
            s for s in spikes
            if str(s.get("identifier", "")).lower() == str(identifier).lower()
        ]
    return {
        "spikes": spikes,
        "last_run": state.get("last_run"),
    }


@query.handler("/status")
def get_status(req):
    """
    Get bot configuration and a run summary.

    The API key is never returned.
    """
    config = {k: v for k, v in query.get_config().items() if k != "api_key"}
    results = state.get("last_results", [])
    return {
        "config": config,
        "assets_read": len(results),
        "spiking_now": sum(1 for r in results if r.get("status") == "spike"),
        "last_run": state.get("last_run"),
    }


if __name__ == "__main__":
    query.run()
