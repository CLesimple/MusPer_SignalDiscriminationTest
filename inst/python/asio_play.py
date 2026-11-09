"""ASIO playback helper for MusPerDiscrimination.

Usage:
    python asio_play.py list
    python asio_play.py play --raw FILE.f32 --rate 44100 --device NAME --channel 1

Requires: pip install sounddevice numpy

`list` prints a JSON array of devices. `play` plays a raw little-endian
float32 mono signal gaplessly on one output channel of an ASIO device
(falls back to a plain multichannel stream if the device is not ASIO), at
unity digital gain.
"""
import argparse
import json
import sys

import numpy as np
import sounddevice as sd


def list_devices():
    apis = sd.query_hostapis()
    out = []
    for i, d in enumerate(sd.query_devices()):
        out.append({
            "index": i,
            "name": d["name"],
            "hostapi": apis[d["hostapi"]]["name"],
            "max_output_channels": d["max_output_channels"],
            "default_samplerate": d["default_samplerate"],
        })
    print(json.dumps(out))


def resolve_device(device):
    if device == "":
        return None
    if device.isdigit():
        return int(device)
    apis = sd.query_hostapis()
    candidates = [
        (i, d) for i, d in enumerate(sd.query_devices())
        if device.lower() in d["name"].lower() and d["max_output_channels"] > 0
    ]
    asio = [c for c in candidates if "ASIO" in apis[c[1]["hostapi"]]["name"]]
    chosen = asio or candidates
    if not chosen:
        sys.exit("Device not found: %s" % device)
    return chosen[0][0]


def play(args):
    x = np.fromfile(args.raw, dtype="<f4")
    if x.size == 0:
        sys.exit("Empty signal.")
    dev = resolve_device(args.device)
    info = sd.query_devices(dev, "output")
    if args.channel > info["max_output_channels"]:
        sys.exit("Channel %d exceeds device channels (%d)."
                 % (args.channel, info["max_output_channels"]))
    extra = None
    if "ASIO" in sd.query_hostapis(info["hostapi"])["name"]:
        extra = sd.AsioSettings(channel_selectors=[args.channel - 1])
        data = x.reshape(-1, 1)
        channels = 1
    else:
        data = np.zeros((x.size, args.channel), dtype="float32")
        data[:, args.channel - 1] = x
        channels = args.channel
    sd.check_output_settings(device=dev, channels=channels,
                             samplerate=args.rate, extra_settings=extra)
    sd.play(data, samplerate=args.rate, device=dev, extra_settings=extra,
            blocking=True)


def main():
    p = argparse.ArgumentParser()
    sub = p.add_subparsers(dest="cmd", required=True)
    sub.add_parser("list")
    pp = sub.add_parser("play")
    pp.add_argument("--raw", required=True)
    pp.add_argument("--rate", type=float, required=True)
    pp.add_argument("--device", default="")
    pp.add_argument("--channel", type=int, default=1)
    args = p.parse_args()
    if args.cmd == "list":
        list_devices()
    else:
        play(args)


if __name__ == "__main__":
    main()
