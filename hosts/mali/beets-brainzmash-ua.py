"""Send the User-Agent BrainzMash approved on requests to its API host.

BrainzMash (https://brainzmash.cc) approves /ws/2 clients one by one and has
no per-user agents yet; its operator told us to send DroppedNeedle's. Beets
has no User-Agent setting, so this wraps its shared HTTP session. Drop it once
BrainzMash issues us our own agent.
"""

from urllib.parse import urlsplit

from beets.plugins import BeetsPlugin
from beetsplug._utils import requests as beets_requests

HOST = "api.brainzmash.cc"
USER_AGENT = (
    "DroppedNeedleApp/v3.2.0 (contact@droppedneedle.com; https://www.droppedneedle.com)"
)

_request = beets_requests.TimeoutAndRetrySession.request


def _request_with_agent(self, method, url, *args, **kwargs):
    if urlsplit(url).hostname == HOST:
        kwargs["headers"] = {**(kwargs.get("headers") or {}), "User-Agent": USER_AGENT}
    return _request(self, method, url, *args, **kwargs)


beets_requests.TimeoutAndRetrySession.request = _request_with_agent


class BrainzmashUserAgent(BeetsPlugin):
    pass
