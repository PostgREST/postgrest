import time
import struct
import ssl
import socket
import re
import threading
import jwt
import subprocess
from datetime import datetime, timedelta, timezone


class Thread(threading.Thread):
    "Variant of threading.Thread that re-raises any exceptions when joining the thread"

    def __init__(self, *args, **kwargs):
        self._exception = None
        super(Thread, self).__init__(*args, **kwargs)

    def run(self):
        try:
            super(Thread, self).run()
        except Exception as e:
            self._exception = e

    def join(self):
        super(Thread, self).join()
        if self._exception is not None:
            raise self._exception


def match_log(output, matchers):
    ito = iter(output)
    itm = iter(matchers)
    nextMatcher = next(itm, None)
    while nextMatcher is not None and (line := next(ito, None)) is not None:
        if re.match(nextMatcher, line) is not None:
            nextMatcher = next(itm, None)
    if nextMatcher is not None:
        raise AssertionError(
            f"Expected log line matching {nextMatcher} not found in output"
        )


def drain_stdout(proc):
    lines = []
    while True:
        chunk = proc.read_stdout(nlines=20)
        if not chunk:
            break
        lines.extend(chunk)
    return lines


def authheader(token):
    "Bearer token HTTP authorization header."
    return {"Authorization": f"Bearer {token}"}


def jwtauthheader(claim, secret):
    "Authorization header with signed JWT."
    return authheader(jwt.encode(claim, secret))


def relativeSeconds(sec):
    return int((datetime.now(timezone.utc) + timedelta(seconds=sec)).timestamp())


def parse_server_timings_header(header):
    """Parse the Server-Timing header into a dict of metric names to values.

    The header is a comma-separated list of metrics, each of which has a name
    and a duration. The duration may be followed by a semicolon and a list of
    parameters, but we ignore those.

    See https://developer.mozilla.org/en-US/docs/Web/HTTP/Headers/Server-Timing
    """
    timings = {}
    for timing in header.split(","):
        name, duration_text, *_ = timing.split(";")
        _, duration = duration_text.split("=")
        timings[name.strip()] = float(duration)
    return timings


def psql_as_superuser(query, capture_output=False):
    cmd = [
        "psql",
        "--username",
        "postgres",
        "--set",
        "ON_ERROR_STOP=1",
    ]
    if capture_output:
        cmd.extend(["--tuples-only", "--no-align"])
    cmd.extend(["-c", query])

    if capture_output:
        return subprocess.check_output(cmd, text=True)

    subprocess.check_call(cmd)


class FaultProxy:
    """A TCP proxy for PostgreSQL that cuts the connection the moment a statement matching `cut_on` goes through.

    It listens on 127.0.0.1 and talks to the PostgreSQL unix socket in `pghost`.
    `cut_after_forward` decides whether the statement still reaches the server (the outcome is then unknown
    to the client) or is dropped. `how` is how the connection ends:
    "fin" (an orderly close), "rst" (a reset), or, with `tls`, "tls-eof" (closed without a TLS close_notify)
    and "tls-close-notify" (a TLS close_notify, then closed).
    """

    SSL_REQUEST = bytes.fromhex("0000000804d2162f")

    def __init__(self, pghost, cut_on, how="fin", cut_after_forward=True, tls=None):
        self.pghost = pghost
        self.cut_on = cut_on
        self.how = how
        self.cut_after_forward = cut_after_forward
        self.tls = tls  # (certfile, keyfile) or None
        self.cuts = 0
        self.server = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        self.server.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
        self.server.bind(("127.0.0.1", 0))
        self.server.listen(16)
        self.port = self.server.getsockname()[1]
        self.armed = threading.Event()
        self.closing = False
        self.is_down = False
        self.live = []

    def down(self):
        "The database is unreachable: close every connection and refuse new ones, until `up`."
        self.is_down = True
        for connection in list(self.live):
            for side in connection:
                try:
                    side.shutdown(socket.SHUT_RDWR)
                except OSError:
                    pass

    def up(self):
        self.is_down = False

    def arm(self):
        "Start cutting: connections made before this behave like a plain proxy."
        self.armed.set()

    def __enter__(self):
        self.acceptor = Thread(target=self._accept, daemon=True)
        self.acceptor.start()
        return self

    def __exit__(self, *args):
        self.closing = True
        self.server.close()

    def _accept(self):
        while not self.closing:
            try:
                client, _ = self.server.accept()
            except OSError:
                return
            Thread(target=self._serve, args=(client,), daemon=True).start()

    def _serve(self, client):
        if self.is_down:
            client.close()
            return
        upstream = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        upstream.connect(f"{self.pghost}/.s.PGSQL.5432")
        self.live.append((client, upstream))
        try:
            first = client.recv(8)
            if first == self.SSL_REQUEST:
                if self.tls:
                    client.sendall(b"S")
                    context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
                    context.load_cert_chain(*self.tls)
                    client = context.wrap_socket(client, server_side=True)
                else:
                    client.sendall(b"N")
                first = b""
            if first:
                upstream.sendall(first)
            muted = threading.Event()
            Thread(target=self._pump_back, args=(upstream, client, muted), daemon=True).start()
            while True:
                data = client.recv(65536)
                if not data:
                    break
                if self.armed.is_set() and self.cut_on in data:
                    self.cuts += 1
                    self.armed.clear()  # one cut per arming
                    muted.set()  # whatever the server answers, the client never hears of it
                    if self.cut_after_forward:
                        upstream.sendall(data)
                        time.sleep(0.3)  # let the server act on it, the client never hears of it
                    self._cut(client)
                    break
                upstream.sendall(data)
        except (OSError, ssl.SSLError):
            pass
        finally:
            upstream.close()

    def _pump_back(self, upstream, client, muted):
        try:
            while True:
                data = upstream.recv(65536)
                if not data:
                    break
                if not muted.is_set():
                    client.sendall(data)
        except (OSError, ssl.SSLError):
            pass

    def _cut(self, client):
        if self.how == "rst":
            client.setsockopt(
                socket.SOL_SOCKET, socket.SO_LINGER, struct.pack("ii", 1, 0)
            )
            client.close()
        elif self.how == "tls-eof":
            # closing an SSLSocket frees the TLS state without a close_notify
            client.close()
        elif self.how == "tls-close-notify":
            try:
                client.unwrap()
            except (OSError, ssl.SSLError):
                pass
            client.close()
        else:
            client.shutdown(socket.SHUT_RDWR)
            client.close()
