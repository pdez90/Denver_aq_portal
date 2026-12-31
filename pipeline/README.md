# Reproduce the historical snapshot

The supplied Python pipeline is preserved here, with two portability fixes: ISO UTC timestamps work on Python 3.10, and missing output directories are created recursively. The dashboard itself is R Shiny.

1. Download `DenverAir_Pipeline.zip` from this repository's `v0.1.0` release (or use the original supplied archive).
2. Extract the archive and copy its `denver/raw/` directory to `pipeline/raw/`.
3. From `pipeline/`, run:

```sh
python3 -m venv .venv
. .venv/bin/activate
python -m pip install -r requirements.txt
python build.py
shasum -a 256 -c checksums.txt
```

Use `sha256sum -c checksums.txt` on Linux. Python 3.10+ is supported. Outputs are written into `pipeline/portal/data/`, preserving the original release checksums. After a successful rebuild, these files should exactly match the repository's `data/` directory. Do not overwrite the published data with a partial or failed build.

`capture.csv` records original acquisition timestamps and hashes. Existing hashes retain their original capture time; unknown inputs use file modification time as a fallback, which should not be interpreted as independently verified acquisition time.

`python build.py --fetch` attempts to download missing historical inputs. It does not refresh existing files, is not a real-time collector, and does not guarantee that upstream files remain unchanged or available. The CEMS download helper additionally requires Playwright and Chromium; the offline rebuild does not. All inputs are listed in `capture.csv`; no API secrets are required for the supplied snapshot.

See `SOURCE_NOTES.md` for the original dataset interpretation notes. Historical instructions there describe the supplied archive's layout; this README and the root README describe the current repository.
