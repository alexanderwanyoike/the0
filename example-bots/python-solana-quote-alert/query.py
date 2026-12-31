"""Read the last successful observation without requesting a new quote."""

from the0 import query, state


@query.handler("/latest")
def latest(req):
    return state.get("latest", {})


if __name__ == "__main__":
    query.run()
