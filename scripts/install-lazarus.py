#!/usr/bin/env python3

import argparse
import os
import re
import subprocess
import sys
import urllib.request
from pathlib import Path
from urllib.parse import quote, unquote


TARGETS = {
    "linux-amd64": ("Lazarus Linux amd64 DEB", ".deb"),
    "linux-i386": ("Lazarus Linux i386 DEB", ".deb"),
    "win32": ("Lazarus Windows 32 bits", ".exe"),
    "win64": ("Lazarus Windows 64 bits", ".exe"),
}


def fetch(url):
    request = urllib.request.Request(
        url,
        headers={
            "User-Agent": "ovoplayer-preview-build",
            "Accept": "text/html,application/xhtml+xml",
        },
    )
    with urllib.request.urlopen(request, timeout=60) as response:
        return response.read().decode("utf-8", errors="replace")


def download(url, destination):
    destination.parent.mkdir(parents=True, exist_ok=True)
    request = urllib.request.Request(
        url,
        headers={"User-Agent": "ovoplayer-preview-build"},
    )
    last_error = None
    for attempt in range(1, 6):
        try:
            with urllib.request.urlopen(request, timeout=300) as response:
                with destination.open("wb") as output:
                    while True:
                        chunk = response.read(1024 * 1024)
                        if not chunk:
                            break
                        output.write(chunk)
            return
        except Exception as error:
            last_error = error
            print(f"Download attempt {attempt}/5 failed: {error}", file=sys.stderr)
            if destination.exists():
                destination.unlink()
    raise RuntimeError(f"Unable to download {url}") from last_error


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("platform", choices=TARGETS)
    parser.add_argument("--version", required=True)
    parser.add_argument("--download-dir", default=".laz")
    args = parser.parse_args()

    folder, extension = TARGETS[args.platform]
    directory = quote(f"{folder}/Lazarus {args.version}")
    page_url = f"https://sourceforge.net/projects/lazarus/files/{directory}"
    html = fetch(page_url)

    pattern = rf'https://[^"\'\s<>]+\.{re.escape(extension.lstrip("."))}(?:/download)?'
    candidates = set(re.findall(pattern, html, flags=re.IGNORECASE))
    version_marker = f"Lazarus {args.version}"

    assets = []
    for candidate in candidates:
        normalized = unquote(candidate)
        if version_marker not in normalized:
            continue
        asset_url = candidate[:-len("/download")] if candidate.endswith("/download") else candidate
        assets.append(asset_url)

    assets = sorted(set(assets), key=lambda url: url.lower())
    if not assets:
        raise RuntimeError(f"No {args.platform} {extension} packages found at {page_url}")

    download_dir = Path(args.download_dir)
    downloaded = []
    for asset_url in assets:
        filename = Path(unquote(asset_url)).name
        destination = download_dir / filename
        print(f"Downloading {asset_url}")
        download(asset_url + "/download", destination)
        downloaded.append(destination)

    if args.platform.startswith("linux"):
        packages = sorted(str(path) for path in downloaded if path.suffix.lower() == ".deb")
        command = ["dpkg", "--force-overwrite", "-i", *packages]
        if os.geteuid() != 0:
            command.insert(0, "sudo")
    else:
        packages = sorted(
            downloaded,
            key=lambda path: (
                0 if "lazarus" in path.name.lower() else
                1 if "cross" not in path.name.lower() else
                2,
                path.name.lower(),
            ),
        )
        command = None
        for installer in packages:
            print(f"Installing {installer}")
            subprocess.check_call([str(installer), "/VERYSILENT", r"/DIR=C:\Lazarus"])

    if command is not None:
        subprocess.check_call(command)


if __name__ == "__main__":
    try:
        main()
    except Exception as error:
        print(error, file=sys.stderr)
        sys.exit(1)
