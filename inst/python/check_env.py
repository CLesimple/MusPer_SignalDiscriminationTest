"""Environment probe for MusPerDiscrimination::check_setup().

Prints one JSON object describing the Python version, whether numpy and
sounddevice import, and (if sounddevice works) the PortAudio host APIs and
output devices. Never fails because of a missing package.
"""
import json
import sys


def main():
    out = {"python": sys.version.split()[0], "executable": sys.executable,
           "packages": {}, "hostapis": [], "devices": [], "errors": {}}

    for name in ("numpy", "sounddevice"):
        try:
            mod = __import__(name)
            out["packages"][name] = getattr(mod, "__version__", "unknown")
        except Exception as e:  # noqa: BLE001 - report every failure
            out["packages"][name] = None
            out["errors"][name] = "%s: %s" % (type(e).__name__, e)

    if out["packages"].get("sounddevice"):
        try:
            import sounddevice as sd
            apis = sd.query_hostapis()
            out["hostapis"] = [a["name"] for a in apis]
            for i, d in enumerate(sd.query_devices()):
                if d["max_output_channels"] > 0:
                    out["devices"].append({
                        "index": i,
                        "name": d["name"],
                        "hostapi": apis[d["hostapi"]]["name"],
                        "max_output_channels": d["max_output_channels"],
                    })
        except Exception as e:  # noqa: BLE001
            out["errors"]["portaudio"] = "%s: %s" % (type(e).__name__, e)

    print(json.dumps(out))


if __name__ == "__main__":
    main()
