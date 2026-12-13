#!/usr/bin/env python3
"""分段并行下载单个文件，并登记到 manifest（url、相对路径、大小、sha256、起止时间）。

用法:
  python -I fetch_parallel.py <url> <dest_dir> <filename> --manifest <tsv> [--workers 24] [--chunk-kb 128]

dest_dir 可以是绝对路径，也可以相对于 manifest 所在目录的上两级（即项目根目录）。
已完成（存在 .done 标记且文件非空）则跳过。
"""
import argparse
import hashlib
import os
import queue
import sys
import threading
import time
import urllib.request
from datetime import datetime, timezone

LOCK = threading.Lock()
DONE_BYTES = [0]


def now():
    return datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def get_total(url, timeout):
    try:
        with urllib.request.urlopen(urllib.request.Request(url, method="HEAD"), timeout=timeout) as r:
            n = r.headers.get("Content-Length")
            if n:
                return int(n)
    except Exception:
        pass
    req = urllib.request.Request(url, headers={"Range": "bytes=0-0"})
    with urllib.request.urlopen(req, timeout=timeout) as r:
        return int(r.headers.get("Content-Range").split("/")[-1])


def fetch_range(url, lo, hi, timeout, retries):
    last = ""
    for attempt in range(retries):
        try:
            req = urllib.request.Request(url, headers={"Range": f"bytes={lo}-{hi}"})
            with urllib.request.urlopen(req, timeout=timeout) as r:
                data = r.read()
            if len(data) == hi - lo + 1:
                return data
            last = f"short read {len(data)}"
        except Exception as e:  # 网络错误重试
            last = repr(e)
        time.sleep(min(60, 2 ** attempt))
    raise RuntimeError(f"range {lo}-{hi} failed after {retries} tries: {last}")


def worker(url, path, tasks, timeout, retries, total):
    with open(path, "r+b") as fh:
        while True:
            try:
                lo, hi = tasks.get_nowait()
            except queue.Empty:
                return
            try:
                data = fetch_range(url, lo, hi, timeout, retries)
                with LOCK:
                    fh.seek(lo)
                    fh.write(data)
                    fh.flush()
                    DONE_BYTES[0] += len(data)
            except Exception as e:
                print(str(e), file=sys.stderr, flush=True)
                tasks.put((lo, hi))
                time.sleep(5)


def sha256_of(path):
    h = hashlib.sha256()
    with open(path, "rb") as fh:
        for block in iter(lambda: fh.read(1 << 20), b""):
            h.update(block)
    return h.hexdigest()


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("url")
    ap.add_argument("dest_dir")
    ap.add_argument("filename")
    ap.add_argument("--manifest", required=True)
    ap.add_argument("--workers", type=int, default=24)
    ap.add_argument("--chunk-kb", type=int, default=128)
    ap.add_argument("--timeout", type=int, default=90)
    ap.add_argument("--retries", type=int, default=12)
    a = ap.parse_args()

    root = os.path.dirname(os.path.dirname(os.path.abspath(a.manifest)))
    dest_dir = a.dest_dir if os.path.isabs(a.dest_dir) else os.path.join(root, a.dest_dir)
    os.makedirs(dest_dir, exist_ok=True)
    out = os.path.join(dest_dir, a.filename)
    marker = out + ".done"
    if os.path.exists(marker) and os.path.exists(out) and os.path.getsize(out) > 0:
        print(f"skip (done): {out}")
        return

    start = now()
    t0 = time.time()
    total = get_total(a.url, a.timeout)
    if os.path.exists(out) and os.path.getsize(out) != total:
        os.remove(out)
    if not os.path.exists(out):
        with open(out, "wb") as fh:
            fh.truncate(total)

    chunk = a.chunk_kb * 1024
    tasks = queue.Queue()
    for lo in range(0, total, chunk):
        tasks.put((lo, min(lo + chunk, total) - 1))

    threads = [threading.Thread(target=worker, args=(a.url, out, tasks, a.timeout, a.retries, total), daemon=True)
               for _ in range(max(1, min(a.workers, tasks.qsize())))]
    for t in threads:
        t.start()
    while any(t.is_alive() for t in threads):
        time.sleep(30)
        el = time.time() - t0
        print(f"  {DONE_BYTES[0] / 1e6:.1f}/{total / 1e6:.1f} MB  {DONE_BYTES[0] / el / 1e3:.1f} KB/s", flush=True)
    for t in threads:
        t.join()
    if os.path.getsize(out) != total or DONE_BYTES[0] != total:
        raise SystemExit(f"incomplete download: {DONE_BYTES[0]} of {total} bytes -> {out}")

    rel = os.path.relpath(out, root).replace("\\", "/")
    with open(a.manifest, "a", encoding="utf-8") as mf:
        mf.write("\t".join([a.url, rel, str(total), sha256_of(out), start, now()]) + "\n")
    with open(marker, "w") as mh:
        mh.write(now() + "\n")
    el = time.time() - t0
    print(f"ok: {rel}  ({total} bytes, {el:.0f} s, {total / el / 1e3:.1f} KB/s)")


if __name__ == "__main__":
    main()
