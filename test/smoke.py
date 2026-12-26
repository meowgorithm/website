"""Run the production image on a private, ephemeral port and check its HTTP responses."""

import hashlib
import http.client
import json
import re
import subprocess
import sys
import time
import tomllib
from pathlib import Path


TEST_KEY = "spgsk_" + "01" * 32
TEST_PUBLIC = "8a88e3dd7409f195fd52db2d3cba5d72ca6709bf1d94121bf3748801b40f6f5c"
TRACKER = "https://spaghetti-analytics.fly.dev/s.js?v=2"
TOKEN_URL = "/spaghetti/token"
PRODUCTION = {
    "Host": "christianrocha.com",
    "X-Forwarded-Proto": "https",
    "User-Agent": "Website-Smoke-Bot/1.0",
}
NAVIGATION = {
    **PRODUCTION,
    "Origin": "https://christianrocha.com",
    "Content-Type": "application/json",
}


def docker(*args):
    return subprocess.check_output(["docker", *args], text=True).strip()


def fetch(port, path, status, *types, headers=None, method="GET", body=None):
    conn = http.client.HTTPConnection("127.0.0.1", port, timeout=5)
    try:
        conn.request(method, path, headers={"User-Agent": PRODUCTION["User-Agent"], **(headers or {})}, body=body)
        response = conn.getresponse()
        content_type = response.headers.get_content_type()
        print(f"{method} {path} {response.status} {content_type}", flush=True)
        if response.status != status or content_type not in types:
            raise AssertionError(f"Expected {status} and {types} for {path}")
        if path in ("/", TOKEN_URL) and "no-store" not in response.headers.get("Cache-Control", ""):
            raise AssertionError("Page and token responses must not be cached")
        if path == TOKEN_URL and "Access-Control-Allow-Origin" in response.headers:
            raise AssertionError("Token endpoint must remain same origin")
        data = response.read()
        if TEST_KEY.encode() in data:
            raise AssertionError("Signing key exposed in response")
        return data
    finally:
        conn.close()


def check_token(token):
    if not re.fullmatch(rf"v1\.{TEST_PUBLIC}\.[0-9]{{10}}\.[a-f0-9]{{32}}\.[a-f0-9]{{128}}", token):
        raise AssertionError("Invalid signed page token")
    if abs(int(token.split(".")[2]) - time.time()) > 30:
        raise AssertionError("Token timestamp does not match the current time")
    return token.split(".")[3]


def navigate(port, status=200, headers=NAVIGATION, body=b'{"path":"/notes"}', method="POST"):
    data = fetch(port, TOKEN_URL, status, "application/json", headers=headers, method=method, body=body)
    result = json.loads(data)
    if status == 200:
        if set(result) != {"token"}:
            raise AssertionError("Unexpected response from signing endpoint")
        return check_token(result["token"])
    if "token" in result:
        raise AssertionError("Token issued for rejected request")


def check(port, signed):
    deadline = time.monotonic() + 20
    while True:
        try:
            home = fetch(port, "/", 200, "text/html").decode()
            break
        except OSError:
            if time.monotonic() >= deadline:
                raise
            time.sleep(0.25)

    if 'id="flags">{"status":200}' not in home:
        raise AssertionError("Missing homepage shell flags")

    production = fetch(port, "/", 200, "text/html", headers=PRODUCTION).decode()
    if not signed:
        if TRACKER in production or "data-token" in production or 'id="flags">{"status":200}' not in production:
            raise AssertionError("Missing key must disable only tracking")
        navigate(port, 503)
        return

    head = production.partition("</head>")[0]
    scripts = re.findall(r'<script\b[^>]*>', head)
    expected = [
        f'src="{TRACKER}"',
        'data-site="9d063237-063e-441f-8905-17d8c36dd03c"',
        f'data-token-url="{TOKEN_URL}"',
        'data-token="',
        'crossorigin="anonymous"',
        'referrerpolicy="no-referrer"',
        'defer',
    ]
    if production.count(TRACKER) != 1 or not any(all(attr in tag for attr in expected) for tag in scripts):
        raise AssertionError("Missing or duplicate production analytics script")
    if "data-spa-only" in production or TRACKER in home:
        raise AssertionError("Analytics should count full page loads on the production domain only")
    reload = fetch(port, "/", 200, "text/html", headers=PRODUCTION).decode()
    nonces = []
    for page in (production, reload):
        token, = re.findall(r'data-token="([^"]+)"', page)
        nonces.append(check_token(token))
    nonces.extend([navigate(port), navigate(port)])
    if len(set(nonces)) != len(nonces):
        raise AssertionError("Repeated visit reused a page token")
    navigate(port, 405, method="GET", body=None)
    navigate(port, 403, {k: v for k, v in NAVIGATION.items() if k != "Origin"})
    for key, value in [
        ("Origin", "https://christianrocha.com.example.org"),
        ("Origin", "null"),
        ("Host", "rocha-website.fly.dev"),
        ("Host", "christianrocha.com:8080"),
        ("X-Forwarded-Proto", "http"),
    ]:
        navigate(port, 403, {**NAVIGATION, key: value})
    navigate(port, 415, {**NAVIGATION, "Content-Type": "text/plain"})
    navigate(port, 413, body=b'{"path":"/' + b"a" * 4100 + b'"}')
    for invalid in [b"bad", b"{}", b'{"path":7}', b'{"path":"/","extra":1}']:
        navigate(port, 400, body=invalid)
    for path in ["", "https://example.org/", "//example.org", "/a?b", "/a#b", "/a\\b", "/" + "x" * 2048]:
        navigate(port, 400, body=json.dumps({"path": path}).encode())
    for headers in [
        {**PRODUCTION, "Host": "rocha-website.fly.dev"},
        {**PRODUCTION, "User-Agent": "Fly-Healthcheck/1.0"},
        {**PRODUCTION, "Sec-Purpose": "prefetch;prerender"},
        {**PRODUCTION, "Purpose": "preview"},
        {**PRODUCTION, "X-Forwarded-Proto": "http"},
    ]:
        if TRACKER in fetch(port, "/", 200, "text/html", headers=headers).decode():
            raise AssertionError("Analytics script present on a background or preview request")

    js = b""
    for attr, ext, types in [
        ("href", "css", ("text/css",)),
        ("src", "js", ("text/javascript", "application/javascript")),
    ]:
        match = re.search(rf'{attr}="/?(static/main\.([0-9a-f]{{7}})\.{ext})"', home)
        if not match:
            raise AssertionError(f"Missing hashed {ext} URL on homepage")
        path, expected_hash = match.groups()
        data = fetch(port, "/" + path, 200, *types)
        # The JS entry point currently imports only CSS, so empty JS is valid.
        if (ext == "css" and not data) or hashlib.sha256(data).hexdigest()[:7] != expected_hash:
            raise AssertionError(f"Invalid asset content for {path}")
        if ext == "js":
            js = data

    if b"Christian Rocha" not in js or b"Copyright \xc2\xa9 " not in js:
        raise AssertionError("Missing rendered homepage content in JS bundle")

    missing = fetch(port, "/missing-smoke-check", 404, "text/html", headers=PRODUCTION)
    if TRACKER.encode() in missing:
        raise AssertionError("Analytics script present on 404 page")
    if b'id="flags">{"status":404}' not in missing or b'<body class="error">' not in missing:
        raise AssertionError("Missing custom 404 shell")
    if b"404 Not Found" not in js:
        raise AssertionError("Missing 404 content in JS bundle")

    fetch(port, "/pgp.asc", 200, "text/plain")


def check_image(image, key):
    config = tomllib.loads(Path("fly.toml").read_text())
    port = str(config["http_service"]["internal_port"])
    env = [f"--env={name}={value}" for name, value in config["env"].items()]
    if key is not None:
        env.append(f"--env=ROCHA_SPAGHETTI_SIGNING_KEY={key}")
    container = docker("run", "--detach", "--pull=never", "-p", f"127.0.0.1::{port}", *env, image)
    try:
        binding = docker("port", container, f"{port}/tcp")
        check(int(binding.rsplit(":", 1)[1]), key == TEST_KEY)
        logs = subprocess.check_output(["docker", "logs", container], stderr=subprocess.STDOUT, text=True)
        if any(s in logs for s in [TEST_KEY, PRODUCTION["User-Agent"], "/notes"]):
            raise AssertionError("Sensitive request or signing data in logs")
        if key != TEST_KEY and "Analytics disabled" not in logs:
            raise AssertionError("Missing startup warning for disabled analytics")
    finally:
        docker("rm", "--force", container)


if __name__ == "__main__":
    for key in [TEST_KEY, None, "invalid"]:
        check_image(sys.argv[1], key)
