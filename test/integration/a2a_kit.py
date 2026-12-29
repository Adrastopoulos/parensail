"""A pytest plugin for the official kit, which has no option for a token. The kit also
repeats its message IDs, and a repeated message is the same task here."""
import itertools, os
import httpx
from tck.requirements import base

send, name, numbers = httpx.Client.send, base.tck_id, itertools.count()

def signed(client, request, **options):
    request.headers["Authorization"] = "Bearer " + os.environ["A2A_TOKEN"]
    return send(client, request, **options)

httpx.Client.send = signed
base.tck_id = lambda text: f"{name(text)}-{next(numbers)}"
