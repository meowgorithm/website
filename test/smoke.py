"""Run the production image on a private, ephemeral port and check its HTTP responses."""

import hashlib
import http.client
import re
import subprocess
import sys
import time
import tomllib
from pathlib import Path


def docker(*args):
    return subprocess.check_output(["docker", *args], text=True).strip()


def fetch(port, path, status, *types):
    conn = http.client.HTTPConnection("127.0.0.1", port, timeout=5)
    try:
        conn.request("GET", path)
        response = conn.getresponse()
        content_type = response.headers.get_content_type()
        print(f"GET {path} {response.status} {content_type}", flush=True)
        if response.status != status or content_type not in types:
            raise AssertionError(f"Expected {status} and {types} for {path}")
        return response.read()
    finally:
        conn.close()


def check(port):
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

    missing = fetch(port, "/missing-smoke-check", 404, "text/html")
    if b'id="flags">{"status":404}' not in missing or b'<body class="error">' not in missing:
        raise AssertionError("Missing custom 404 shell")
    if b"404 Not Found" not in js:
        raise AssertionError("Missing 404 content in JS bundle")

    fetch(port, "/pgp.asc", 200, "text/plain")


def main(image):
    config = tomllib.loads(Path("fly.toml").read_text())
    port = str(config["http_service"]["internal_port"])
    env = [f"--env={key}={value}" for key, value in config["env"].items()]
    container = docker("run", "--detach", "--pull=never", "-p", f"127.0.0.1::{port}", *env, image)
    try:
        binding = docker("port", container, f"{port}/tcp")
        check(int(binding.rsplit(":", 1)[1]))
    except Exception:
        subprocess.run(["docker", "logs", container], check=False)
        raise
    finally:
        docker("rm", "--force", container)


if __name__ == "__main__":
    main(sys.argv[1])
