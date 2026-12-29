# [OvoPlayer](https://ovoplayer.altervista.org)

[![CI](https://github.com/varianus/ovoplayer/actions/workflows/CI.yml/badge.svg)](https://github.com/varianus/ovoplayer/actions/workflows/CI.yml)
![Stable 1.4.0](https://img.shields.io/badge/release_candidate-1.4.0-yellow.svg?style=flat)](https://sourceforge.net/projects/ovoplayer/files/1.4.0/)
[![Development 1.5.0](https://img.shields.io/badge/development-1.5.0-red.svg?style=flat)](https://sourceforge.net/projects/ovoplayer/files/1.5.0/)
[![License: GPL v2+](https://img.shields.io/badge/license-GPLv2+-blue.svg?style=flat)](LICENSE.txt)

**OvoPlayer** is a free, open-source, multi-platform music manager and audio player built with Free Pascal and Lazarus.

## Downloads

Windows installers and Debian packages are available on the [OvoPlayer downloads page](https://ovoplayer.altervista.org/downloads) and on [SourceForge](https://sourceforge.net/projects/ovoplayer/files/).

## Features

- **Audio Playback:** Supports MP3, FLAC, and OGG across all audio engines, plus WMA, APE, M4A, and Opus depending on the selected engine.
- **Smart & Classic Playlists:** Import and export common playlist formats including M3U, M3U8, ASX, PLS, XSPF, BSPL, and WPL, plus dynamic rule-based smart playlists.
- **Collection Management:** Organize large libraries of thousands of tracks by artist, album artist, album, genre, or year with fast filtering, ratings, and tag editing.
- **10-Band Equalizer:** Built-in graphic equalizer with 18 default presets and custom preset saving.
- **Multiple Audio Engines:** Choose the backend that works best on your system:
  - **Windows:** DirectShow, MediaFoundation, VLC, BASS, libMPV, MPlayer
  - **Linux:** VLC, GStreamer, MPlayer, Xine, libMPV, BASS
- **Cross-Platform:** Runs natively on Windows (32-bit & 64-bit) and Linux (amd64 & i386), with a companion command-line controller (`ovoplayerctrl`).

## Screenshot

![OvoPlayer Screenshot](https://ovoplayer.altervista.org/images/OVOPlayer_scrn1.png)

## Building from Source

> **Important (Version 1.5.0+):** Developers migrating from earlier versions **must uninstall/remove the `mcaselli` package** from Lazarus *before* opening `src/ovoplayer.lpi`, as it conflicts with `ovocomponents`.
>
> In Lazarus: **Package → Install/Uninstall Packages…**, select `mcaselli`, click **Uninstall selection**, then **Save and rebuild IDE**.

### Prerequisites

- [Free Pascal 3.2.2](https://www.freepascal.org/) (latest fixes branch) or newer
- [Lazarus 4.8](https://www.lazarus-ide.org/) or newer
- Required Lazarus packages:
  - [MetaDarkStyle](https://github.com/zamtmn/metadarkstyle) (also available via Lazarus OPM)
  - [ovocomponents](https://github.com/varianus/ovocomponents)

On Debian/Ubuntu Linux, install the native build dependencies:

```bash
sudo apt-get install libgtk-3-dev libxml2-utils
