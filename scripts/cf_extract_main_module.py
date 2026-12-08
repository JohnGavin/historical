"""Extract the main module's bytes from a Cloudflare Workers script read reply.

Used by scripts/cf_worker_deploy.sh. The API answers GET .../workers/scripts/<name> with
multipart/form-data (one part per module), not raw text.

Usage: python3 -I cf_extract_main_module.py RAW_REPLY HEADER_FILE OUT_FILE

RAW_REPLY is the response body; HEADER_FILE the response headers (curl -D); OUT_FILE receives the
bytes of the part named worker.js (else the only part), byte for byte: the CRLF before the next
boundary belongs to the boundary and is dropped, nothing else is touched. A reply that is not
multipart (no multipart Content-Type and no boundary line first) is raw content and is copied.
Exit 0 ok, 1 the reply cannot be parsed (nothing is written), 3 the reply is well formed
multipart but has no identifiable main module (nothing is written).
"""
import re
import sys


def main(raw_path, hdr_path, out_path):
    with open(raw_path, "rb") as f:
        raw = f.read()
    ct = ""
    try:
        with open(hdr_path, "rb") as f:
            for line in f.read().decode("latin-1").splitlines():
                if line.lower().startswith("content-type:"):
                    ct = line.split(":", 1)[1].strip()
    except OSError:
        pass

    boundary = None
    if "multipart/" in ct.lower():
        m = re.search(r'boundary=(?:"([^"]+)"|([^;\s]+))', ct, re.I)
        if not m:
            return 1
        boundary = (m.group(1) or m.group(2)).encode()
    elif raw.startswith(b"--"):
        m = re.match(rb"--([^\r\n]+)\r\nContent-Disposition:", raw, re.I)
        if m:
            boundary = m.group(1)

    if boundary is None:
        body = raw
    else:
        pieces = (b"\r\n" + raw).split(b"\r\n--" + boundary)
        if pieces[0].strip() != b"" or len(pieces) < 3 or not pieces[-1].startswith(b"--"):
            return 1
        parts = []
        for p in pieces[1:-1]:
            if not p.startswith(b"\r\n"):
                return 1
            p = p[2:]
            i = p.find(b"\r\n\r\n")
            if i < 0:
                return 1
            m = re.search(r'(?<![A-Za-z])name="([^"]*)"', p[:i].decode("latin-1"))
            parts.append((m.group(1) if m else None, p[i + 4:]))
        named = [b for n, b in parts if n == "worker.js"]
        if len(named) == 1:
            body = named[0]
        elif len(parts) == 1:
            body = parts[0][1]
        else:
            # well formed, but no part is identifiable as the main module (several parts, none
            # named worker.js, or several named worker.js): not malformed, just no main module
            return 3

    with open(out_path, "wb") as f:
        f.write(body)
    return 0


if __name__ == "__main__":
    if len(sys.argv) != 4:
        sys.exit(2)
    sys.exit(main(*sys.argv[1:4]))
