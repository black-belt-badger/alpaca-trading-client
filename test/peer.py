"""Independent, synthetic wire oracle. Run only through namespace.sh."""
import os
from pathlib import Path
import select
import socket
import ssl
import subprocess
import sys
import time

HOST = "paper-api.alpaca.markets"
IP = "127.0.0.1"


def require(ok, label):
    if not ok:
        raise RuntimeError(label)


require(socket.if_nameindex() == [(1, "lo")], "interfaces")
require(Path("bundle").samefile("/etc/ssl/certs/ca-certificates.crt"), "private trust")
require(Path("/etc/nsswitch.conf").read_text() == "hosts: files\n", "resolver")
require({a[4] for a in socket.getaddrinfo(HOST, 443)} == {(IP, 443)}, "address")
Path("conf").write_text("[req]\ndistinguished_name=dn\n[dn]\n")


def openssl(*args):
    subprocess.run(["openssl", *args], check=True, stdout=subprocess.DEVNULL,
                   stderr=subprocess.DEVNULL)


def key(name, subject, *opts):
    openssl("req", "-config", "conf", "-new", "-nodes", "-newkey", "ec",
            "-pkeyopt", "ec_paramgen_curve:prime256v1", "-subj", "/CN=" + subject,
            "-keyout", name + ".key", "-out", name, *opts)


for ca in ("bundle", "unknown"):
    key(ca, ca, "-x509", "-days", "1", "-addext", "basicConstraints=critical,CA:TRUE")

sni = []


def server(name, domain, ca):
    key(name, domain)
    Path("ext").write_text("subjectAltName=DNS:" + domain + "\nextendedKeyUsage=serverAuth\n")
    openssl("x509", "-req", "-in", name, "-CA", ca, "-CAkey", ca + ".key", "-days", "1",
            "-set_serial", "15", "-extfile", "ext", "-out", "leaf")
    context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
    context.load_cert_chain("leaf", name + ".key")
    context.sni_callback = lambda sock, value, ctx: sni.append(value)
    return context


good = server("good", HOST, "bundle")
wrong = server("wrong", "else.invalid", "bundle")
foreign = server("foreign", HOST, "unknown")


def listener(port):
    sock = socket.socket()
    sock.bind((IP, port))
    sock.listen()
    sock.settimeout(10)
    return sock


origin = listener(443)
proxy = listener(8443)
redirect = listener(8080)
listeners = [origin, proxy, redirect]


def unexpected_connection():
    return bool(select.select(listeners, [], [], 0)[0])


# The very same check used after each operation must detect an extra
# connection to the origin and traffic to each forbidden destination.
for sink in listeners:
    with socket.create_connection(sink.getsockname()) as probe:
        probe.sendall(b"probe")
        require(unexpected_connection(), "connection counter canary")
        with sink.accept()[0] as seen:
            require(seen.recv(10) == b"probe", "sink canary")
    require(not unexpected_connection(), "canary reset")
environment = {k: "http://127.0.0.1:8443" for k in
               ("http_proxy", "HTTP_PROXY", "https_proxy", "HTTPS_PROXY", "all_proxy", "ALL_PROXY")}
environment.update(APCA_API_BASE_URL="http://127.0.0.1:8080", APCA_API_KEY_ID="poison-id",
                   APCA_API_SECRET_KEY="poison-secret", SYSTEM_CERTIFICATE_PATH="unknown",
                   SSL_CERT_FILE="unknown", SSLKEYLOGFILE="no-key-log", LANG="C.UTF-8")
child = subprocess.Popen([sys.argv[1], "peer"], env=environment, stdin=subprocess.PIPE,
                         stdout=subprocess.PIPE, stderr=subprocess.PIPE, bufsize=0)

uid = "21212121-3456-789a-bcde-ffabccddeeff"
lookup = "orders:by_client_order_id?client_order_id="
start = "2032-03-04T01%3A02%3A03Z"
end = "2032-03-04T02%3A03%3A04Z"
targets = [
    "account", "clock", "assets", "assets/AB%2FCD", "positions", "positions/Q.X",
    "orders", "orders/" + uid + "?nested=false", lookup + "mark%2B%20%25%3D%CE%BB%26",
    lookup + "test%252Fcase", lookup + "x", lookup + "x"*128, "orders/" + uid,
    "orders/" + uid + "?nested=true", "assets/" + uid, "positions/CD%2FEF",
    "assets?status=active", "assets?asset_class=crypto", "assets?exchange=ARCA,NYSE",
    "assets?attributes=ipo,has_options", "assets?status=inactive&asset_class=us_index&exchange=INDEX&attributes=ipo",
    "orders?status=open", "orders?status=closed", "orders?limit=1", "orders?limit=500",
    "orders?after=" + start, "orders?until=" + end, "orders?direction=asc",
    "orders?nested=false", "orders?symbols=AA,A%2BB%20%26%CE%BB", "orders?side=buy",
    "orders?asset_class=us_equity,crypto", "orders?before_order_id=A%26%3D", "orders?after_order_id=B%25",
    f"orders?status=all&limit=1&after={start}&until={end}&direction=desc&nested=true&symbols=AB,CD&side=sell&asset_class=all"
]
order = b'{"type":"limit","notional":null,"time_in_force":"gtc"}'
bodies = [
    b'{"id":"22222222-3333-4444-5555-666666666666","status":"SYNTH","equity":"432.123"}',
    b'{"timestamp":"2032-01-03T11:00:00Z","is_open":true,"next_open":"2032-01-04T10:00:00Z","next_close":"2032-01-03T19:00:00Z"}',
    b'[]',
    b'{"id":"22222222-3333-4444-5555-666666666667","class":"crypto","exchange":"CRYPTO","symbol":"AB/CD","name":"Pair","status":"inactive","tradable":false,"marginable":false,"shortable":false,"fractionable":false}',
    b'[]',
    b'{"asset_id":"22222222-3333-4444-5555-666666666668","symbol":"Q.X","asset_class":"us_equity","exchange":"","asset_marginable":false,"qty":"3","side":"short","cost_basis":"3","market_value":"3","avg_entry_price":"1","current_price":"1","lastday_price":"1","change_today":"0","unrealized_pl":"0","unrealized_plpc":"0","unrealized_intraday_pl":"0","unrealized_intraday_plpc":"0"}',
    b'[]', order, order
]
attempts = requests = 0


def command(value):
    child.stdin.write((value + "\n").encode())


def read_exact(sock, count):
    data = b""
    while len(data) < count:
        part = sock.recv(count - len(data))
        require(part, "short handshake record")
        data += part
    return data


def answer(expected):
    require(select.select([child.stdout], [], [], 12)[0], "result timeout")
    actual = child.stdout.readline()
    require(actual == (expected + "\n").encode(), f"result case {attempts}, expected {expected}")
    require(not unexpected_connection(), "extra connection")
    require(not Path("no-key-log").exists(), "unexpected key log")


def check_request(tls, index, receive):
    global requests
    data = b""
    while b"\r\n\r\n" not in data:
        part = receive()
        require(part and len(data) < 4096, "incomplete request")
        data += part
    wanted = (f"GET /v2/{targets[index]} HTTP/1.1\r\nHost: {HOST}\r\n"
              "Connection: close\r\nAccept-Encoding: identity\r\n"
              "APCA-API-KEY-ID: fixture+key\r\nAPCA-API-SECRET-KEY: fixture%secret\r\n\r\n")
    require(data == wanted.encode() and tls.pending() == 0, "wire mismatch")
    requests += 1


def exercise(wire, expected, index=4, mode="ordinary", context=good, clean=False, split_at=None):
    global attempts
    command(f"{index} {mode}")
    with origin.accept()[0] as raw:
        attempts += 1
        raw.settimeout(8)
        try:
            tls = context.wrap_socket(raw, server_side=True)
        except ssl.SSLError:
            require(context is not good, "valid handshake")
        else:
            with tls:
                require(context is good, "bad certificate accepted")
                check_request(tls, index, lambda: tls.recv(4096))
                if split_at is not None:
                    # Queue two TLS records in one TCP transmission. Keep
                    # the connection open until the client finishes.
                    tls.setsockopt(socket.IPPROTO_TCP, socket.TCP_CORK, 1)
                    tls.sendall(wire[:split_at])
                    tls.sendall(wire[split_at:])
                    tls.setsockopt(socket.IPPROTO_TCP, socket.TCP_CORK, 0)
                elif mode == "fragment":
                    for byte in wire:
                        tls.sendall(bytes([byte]))
                else:
                    tls.sendall(wire)
                if mode == "cancel":
                    command("cancel")
                if mode == "slow":
                    for _ in range(40):
                        time.sleep(.1)
                        try:
                            tls.sendall(b" ")
                        except OSError:
                            break
                if clean:
                    tls.unwrap().close()
                elif wire and mode != "cut":
                    try:
                        require(tls.recv(1) == b"", "unexpected body or replay")
                    except (ConnectionResetError, BrokenPipeError):
                        pass
                    except ssl.SSLError as exc:
                        require(exc.reason == "UNEXPECTED_EOF_WHILE_READING", "TLS close")
    require(sni == [HOST], "SNI")
    sni.clear()
    answer(expected)


def queued_record(frame, split, extra=False, mode="ordinary"):
    """Coalesce the response and a chosen prefix of the next TLS record."""
    global attempts
    command(f"4 {mode}")
    with origin.accept()[0] as raw:
        attempts += 1
        raw.settimeout(8)
        raw.setsockopt(socket.IPPROTO_TCP, socket.TCP_NODELAY, 1)
        incoming, outgoing = ssl.MemoryBIO(), ssl.MemoryBIO()
        tls = good.wrap_bio(incoming, outgoing, server_side=True)

        def drive(operation):
            while True:
                try:
                    result = operation()
                except ssl.SSLWantReadError:
                    raw.sendall(outgoing.read())
                    block = raw.recv(16384)
                    require(block, "early EOF")
                    incoming.write(block)
                else:
                    raw.sendall(outgoing.read())
                    return result

        drive(tls.do_handshake)
        check_request(tls, 4, lambda: drive(lambda: tls.read(4096)))
        require(sni == [HOST], "SNI")
        sni.clear()
        tls.write(frame)
        response = outgoing.read()
        if extra:
            tls.write(b"extra")
        else:
            try:
                tls.unwrap()
            except ssl.SSLWantReadError:
                pass  # close_notify is ready, the peer has not replied.
        record = outgoing.read()
        require(len(record) > 8, "missing follow-up record")
        raw.sendall(response + record[:split])
        if mode == "slow":
            answer("TimedOut (Just 200)")
        elif mode == "cancel":
            time.sleep(.025)
            command("cancel")
            answer("cancelled")
        else:
            if split is not None:
                time.sleep(.025)
                try:
                    raw.sendall(record[split:])
                except (ConnectionResetError, BrokenPipeError):
                    require(split == 0, "abandoned partial record")
            answer(invalid if extra else ok)


def reply(status, body=b"[]", more=b""):
    return f"HTTP/1.1 {status} Synthetic\r\nContent-Length: {len(body)}\r\n".encode() + more + b"\r\n" + body


ok = "Success 200"
hints = b"x-Ratelimit-LIMIT: 7\r\nX-RateLimit-Remaining: 0\r\nX-Ratelimit-Reset: 99\r\n"
early = b"HTTP/1.1 103 Early Hints\r\nLink: </ignored>\r\nX-RateLimit-Limit: 3\r\n\r\n"
for i, body in enumerate(bodies):
    exercise(early + reply(200, body, hints), ok, i, "rates")
    exercise(early + reply(429, body, hints), "Failure 429 Throttled", i, "rates")
    exercise(early + reply(500, body, hints), "Failure 500 ServerFailure", i)
print("PASS nine routes with 103 followed by 200/429/500")
for i in range(9, len(targets)):
    exercise(reply(403), "Failure 403 Forbidden", i)
print("PASS query combinations and exact request bytes")
exercise(reply(200, b"[" + order + b"]"), ok, 23)
for code, category in [(101, "UnexpectedStatus"), (204, "UnexpectedSuccess"), (207, "UnexpectedSuccess"),
                       (400, "ClientFailure"), (401, "Authentication"), (403, "Forbidden"),
                       (404, "NotFound"), (422, "ClientFailure"), (429, "Throttled"),
                       (503, "ServerFailure"), (600, "UnexpectedStatus")]:
    exercise(reply(code, b"private-message{"), f"Failure {code} {category}")
for code, location in zip([301, 302, 303, 307, 308],
                          ["http://127.0.0.1:8080/", "https://api.alpaca.markets/",
                           "https://paper-api.alpaca.markets.invalid/", "https://127.0.0.1:8080/", "/v2/account"]):
    exercise(reply(code, b"[]", f"Location: {location}\r\nSet-Cookie: x=y\r\n".encode()),
             f"Failure {code} Redirect")
exercise(reply(200, more=b"Set-Cookie: x=y\r\nConnection: keep-alive\r\n"), ok)
exercise(reply(200), ok)
good.maximum_version = ssl.TLSVersion.TLSv1_2
exercise(reply(200), ok)
good.maximum_version = ssl.TLSVersion.TLSv1_3
exercise(reply(200, more=b"X-RateLimit-Limit: 7\r\nx-ratelimit-remaining: 8\r\nX-RateLimit-Reset: -1\r\n"),
         ok, mode="badRates")
exercise(reply(429, more=hints + b"X-RateLimit-Remaining: 2\r\nX-RateLimit-Reset: abc\r\n"),
         "Failure 429 Throttled", mode="badRates")
for body in (b"", b"{", b"[{}]", b"null"):
    exercise(reply(200, body), "Failure 200 MalformedSuccess")
print("PASS status, redirects, stale connection, rates and malformed projections")

line = b"HTTP/1.1 200 OK\r\n"
chunked = line + b"Transfer-Encoding: chunked\r\n\r\n"
invalid = "InvalidResponse (Just 200)"
large = "BodyTooLarge 200"
for encoding in (b"gzip", b"br", b"gzip, identity", b"identity\r\ncontent-encoding: gzip"):
    exercise(reply(200, more=b"Content-Encoding: " + encoding + b"\r\n"), "UnsupportedEncoding 200")
exercise(b"HTTP/1.1 100 Continue\r\n\r\n" + early + early + chunked + b"1\r\n[\r\n1\r\n]\r\n0\r\nX-End: ok\r\n\r\n", ok)
exercise(b"HTTP/1.1 102 Processing\r\n\r\n" + early + chunked + b"2\r\n[]\r\n0\r\n\r\n", ok, mode="fragment")
exercise(line + b"Content-Length:\t2  \r\nContent-Encoding: Identity\r\n\r\n[]", ok)
for raw in (b"HTTP/1.1 020 Bad\r\n\r\n", b"HTTP/1.1 2000 Bad\r\n\r\n",
            b"HTTP/1.1 20x Bad\r\n\r\n", b"X 200 OK\r\n\r\n", b"HTTP/1.1 200 OK\n\n[]",
            b"HTTP/1.1 103 Hints\r\nContent-Length: 1\r\n\r\nx" + reply(200)):
    exercise(raw, "InvalidResponse Nothing")
for field in (b"Content-Length: -1", b"Content-Length: 2x", b"Content-Length: 2\r\nContent-Length: 2",
              b"Content-Length: 2\r\nTransfer-Encoding: chunked", b"Transfer-Encoding: gzip",
              b"Transfer-Encoding: chunked, chunked", b"bad : name", b" fold", b"X: a\x00b",
              b"X:" + b"a"*8191, b"X:a\r\n"*101, (b"X:" + b"a"*8000 + b"\r\n")*9):
    exercise(line + field + b"\r\n\r\n[]", invalid)
for raw in (b"-1\r\n", b"2junk\r\n[]\r\n0\r\n\r\n", b"2\r\n[]xx\r\n",
            b"2\r\n[]\r\n0\r\nContent-Length: 0\r\n\r\n"):
    exercise(chunked + raw, invalid)
for raw in (line + b"Content-Length: 9\r\n\r\n[]", line + b"\r\n[]", chunked + b"2\r\n[]\r\n",
            chunked + b"2\r\n[]\r\n0\r\n", line + b"X: cut"):
    exercise(raw, invalid, mode="cut")
exercise(b"", "InvalidResponse Nothing")
exercise(early, "InvalidResponse Nothing", mode="cut")
exercise(line + b"\r\n[]", ok, clean=True)
exercise(reply(200, b"[]      "), ok, mode="small")
exercise(reply(200, b"[]       "), large, mode="small")
exercise(chunked + b"2\r\n[]\r\n7\r\n", large, mode="small")
exercise(line + b"\r\n[]       ", large, mode="small")
for frame in (line + b"Content-Length: 2\r\n\r\n[]", chunked + b"2\r\n[]\r\n0\r\n\r\n"):
    exercise(frame + b"extra", invalid)
    for version in (ssl.TLSVersion.TLSv1_2, ssl.TLSVersion.TLSv1_3):
        good.maximum_version = version
        good.minimum_version = version
        exercise(frame, ok, split_at=len(frame) - 1)
        exercise(frame + b"extra", invalid, split_at=len(frame))
        # Whole, idle, split inside header, split inside ciphertext.
        for split in (None, 0, 1, 8):
            queued_record(frame, split)
        for split in (1, 8):
            queued_record(frame, split, extra=True)
        good.minimum_version = ssl.TLSVersion.TLSv1_2
queued_record(reply(200), 1, mode="slow")
queued_record(reply(200), 8, mode="cancel")
print("PASS fragmented TLS close_notify, surplus, deadline and cancellation")
print("PASS length and chunked boundaries across queued TLS records")
exercise(line + b"Content-Length: 33554433\r\n\r\n", large)
exercise(line + b"Content-Length: " + b"9"*90 + b"\r\n\r\n", large)
exercise(early + early + reply(200), "InvalidResponse Nothing", mode="small")
exercise(line + b"X:" + b"a"*46 + b"\r\nContent-Length: 2\r\n\r\n[]", ok, mode="small")
exercise(line + b"X:" + b"a"*47 + b"\r\nContent-Length: 2\r\n\r\n[]", invalid, mode="small")
exercise(line + b"X:a\r\n"*4 + b"Content-Length: 2\r\n\r\n[]", ok, mode="small")
exercise(line + b"X:a\r\n"*5 + b"Content-Length: 2\r\n\r\n[]", invalid, mode="small")
print("PASS informational, body, encoding, framing and header bounds")
for cert in (wrong, foreign):
    exercise(b"", "TransportFailed Nothing", context=cert)
command("4 slow")
with origin.accept()[0] as raw:
    attempts += 1
    raw.settimeout(6)
    header = read_exact(raw, 5)
    require(header[0] == 22, "TLS handshake")
    read_exact(raw, int.from_bytes(header[-2:], "big"))
    answer("TimedOut Nothing")
    require(not raw.recv(1), "handshake cleanup")
exercise(line + b"Content-Length: 500\r\n\r\n[", "cancelled", mode="cancel")
started = time.monotonic()
exercise(line + b"Content-Length: 500\r\n\r\n[", "TimedOut (Just 200)", mode="slow")
require(2 <= time.monotonic() - started < 5, "whole deadline")
exercise(reply(200), ok)
Path("bundle").write_bytes(b"")
command("4 ordinary")
answer("SetupFailed")
child.stdin.close()
require(child.wait(timeout=5) == 0 and not child.stdout.read() and not child.stderr.read(), "engine output")
require(not select.select(listeners, [], [], .05)[0], "late traffic")
require(attempts == requests + 3, "connection count")
print(f"PASS TLS, cancellation, timeout, setup, {attempts} connections, {requests} exact requests, zero extra traffic")
