"""Every test run is capped, so a runaway search fails instead of freezing
the computer."""

import resource
import signal

MAX_BYTES = 2 * 1024**3
MAX_SECONDS = 60

_, hard = resource.getrlimit(resource.RLIMIT_AS)
soft = MAX_BYTES if hard == resource.RLIM_INFINITY else min(MAX_BYTES, hard)
resource.setrlimit(resource.RLIMIT_AS, (soft, hard))
signal.alarm(MAX_SECONDS)
