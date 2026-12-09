# /// script
# requires-python = ">=3.10"
# dependencies = []
# ///
"""Upload sheet-music PNGs and/or audio files for a song to an Airsequel database.

Steps performed:
  1. Insert a new row into the `songs` table via the GraphQL API and read its
     rowid (skipped when --song-id attaches files to an existing song).
  2. Record the current max rowid of the `files` table.
  3. Run `airput upload` to insert the PNGs and/or audio files into the `files`
     table (airput sets `filetype` from each file's extension).
  4. Find the newly inserted files (rowid > previous max) and set their
     `song_id` to the song and give each a human-readable `name`.

The API token is read from the AIRSEQUEL_API_TOKEN environment variable.
Only the standard library is used, so it runs with `uv run upload_song.py`.
"""

from __future__ import annotations

import argparse
import json
import os
import re
import subprocess
import sys
import urllib.error
import urllib.request
from pathlib import Path

DEFAULT_HOST = "https://www.airsequel.com"
DEFAULT_DBID = "01h9rq1ra1v1bj882hbramm3q2"

# Audio file extensions recognized as audio recordings (mirrors
# Types.File.audioFiletypes in the Elm app).
AUDIO_EXTS = {".mp3", ".m4a", ".aac", ".ogg", ".oga", ".opus", ".wav", ".flac"}

# Page-image extensions: any of these is treated as a page (mirrors
# Types.File.imageFiletypes in the Elm app). PNG is the common case, but scans
# may also arrive as JPEG, etc.
PAGE_IMAGE_EXTS = {
    ".png", ".jpg", ".jpeg", ".gif", ".webp", ".bmp", ".svg", ".tif", ".tiff", ".avif"
}

# Page-document extensions: a PDF (e.g. a preview score when page PNGs are
# unavailable) or a LilyPond source, which the app engraves in the browser.
# Both are rendered page by page; a song with several sources (e.g. scanned
# PNGs and a .ly) lets the play views switch between them.
PAGE_DOC_EXTS = {".pdf", ".ly"}


def die(msg: str) -> "NoReturn":  # type: ignore[name-defined]
    print(f"ERROR: {msg}", file=sys.stderr)
    sys.exit(1)


def gql_literal(value) -> str:
    """Render a Python value as a GraphQL literal (avoids guessing input type names)."""
    if isinstance(value, bool):
        return "true" if value else "false"
    if isinstance(value, int):
        return str(value)
    # json.dumps produces a valid GraphQL string literal (double-quoted, escaped).
    return json.dumps(str(value))


def gql_object(fields: dict) -> str:
    """Render a dict as a GraphQL object literal, skipping None values."""
    parts = [f"{k}: {gql_literal(v)}" for k, v in fields.items() if v is not None]
    return "{" + ", ".join(parts) + "}"


def run_query(endpoint: str, token: str, query: str) -> dict:
    body = json.dumps({"query": query}).encode("utf-8")
    req = urllib.request.Request(
        endpoint,
        data=body,
        headers={
            "Content-Type": "application/json",
            "Authorization": f"Bearer {token}",
        },
        method="POST",
    )
    try:
        with urllib.request.urlopen(req) as resp:
            payload = json.loads(resp.read().decode("utf-8"))
    except urllib.error.HTTPError as err:
        die(f"HTTP {err.code} from GraphQL API: {err.read().decode('utf-8', 'replace')}")
    except urllib.error.URLError as err:
        die(f"Could not reach GraphQL API: {err}")

    if payload.get("errors"):
        die("GraphQL errors: " + json.dumps(payload["errors"], indent=2))
    return payload.get("data") or {}


def page_number(path: Path) -> str:
    """Derive the page number from a filename like `07.png` -> '07'.

    Zero-padding is kept so names sort correctly. Falls back to the stem.
    """
    digits = re.findall(r"\d+", path.stem)
    return digits[-1] if digits else path.stem


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "directory",
        nargs="?",
        help="Directory containing the PNG pages (00.png … xx.png) and/or audio "
        "files. Optional when only --audio files are given.",
    )
    parser.add_argument(
        "--audio",
        nargs="+",
        default=[],
        metavar="PATH",
        help="Audio file(s) to attach (mp3, m4a, …). Combine with a directory or "
        "use on its own to add audio to an existing song (with --song-id).",
    )
    parser.add_argument(
        "--no-dir-audio",
        action="store_true",
        help="Do not auto-attach audio files found in the directory; only "
        "upload audio passed via --audio.",
    )
    parser.add_argument(
        "--no-dir-pdf",
        action="store_true",
        help="Do not auto-attach PDF/LilyPond page-documents found in the directory "
        "(e.g. when full PNG pages already cover the song).",
    )
    parser.add_argument(
        "--no-dir-png",
        action="store_true",
        help="Do not auto-attach PNG files found in the directory (e.g. when the "
        "only PNG is a cover/headshot and a preview-score PDF stands in for pages).",
    )
    parser.add_argument(
        "--song-id",
        type=int,
        help="Attach the files to this existing song instead of inserting a new "
        "one. When set, song metadata flags are ignored.",
    )
    parser.add_argument("--name", help="Song name (required unless --song-id is set)")
    parser.add_argument("--interpreter")
    parser.add_argument("--composer")
    parser.add_argument("--arranger")
    parser.add_argument("--instrumentation")
    parser.add_argument("--style")
    parser.add_argument("--tempo")
    parser.add_argument("--key")
    parser.add_argument("--description", help="Markdown description (rendered in the app)")
    parser.add_argument(
        "--description-file",
        help="Read the description from this file (avoids shell-escaping long markdown)",
    )
    parser.add_argument("--favorite", action="store_true", help="Mark the song as a favorite")
    parser.add_argument(
        "--name-template",
        default="{name} {page}",
        help="Template for each page's name. Placeholders: {name} {page} {stem}",
    )
    parser.add_argument(
        "--audio-name-template",
        default="{name} (audio)",
        help="Template for each audio file's name. Placeholders: {name} {stem}",
    )
    parser.add_argument(
        "--pdf-name-template",
        default="{name}",
        help="Template for each PDF/LilyPond page-document's name. Placeholders: {name} {stem}",
    )
    parser.add_argument("--dbid", default=DEFAULT_DBID)
    parser.add_argument("--host", default=DEFAULT_HOST)
    parser.add_argument("--airput", default="airput", help="Path to the airput binary")
    parser.add_argument(
        "--dry-run",
        action="store_true",
        help="Print what would happen without inserting or uploading",
    )
    args = parser.parse_args()

    token = os.environ.get("AIRSEQUEL_API_TOKEN")
    if not token:
        die("AIRSEQUEL_API_TOKEN environment variable is not set.")

    endpoint = f"{args.host}/dbs/{args.dbid}/graphql"

    # Collect the files to upload: PNG pages, PDF page-documents and audio files.
    pngs: list[Path] = []
    pdfs: list[Path] = []
    audio: list[Path] = []

    if args.directory:
        directory = Path(args.directory).expanduser()
        if not directory.is_dir():
            die(f"Not a directory: {directory}")
        # Skip macOS AppleDouble metadata files ("._foo.png") — they match by
        # extension but contain resource-fork data, not real content.
        entries = [p for p in directory.iterdir() if not p.name.startswith("._")]
        if not args.no_dir_png:
            pngs = sorted(p for p in entries if p.suffix.lower() in PAGE_IMAGE_EXTS)
        if not args.no_dir_pdf:
            pdfs = sorted(p for p in entries if p.suffix.lower() in PAGE_DOC_EXTS)
        if not args.no_dir_audio:
            audio += sorted(p for p in entries if p.suffix.lower() in AUDIO_EXTS)

    for spec in args.audio:
        p = Path(spec).expanduser()
        if not p.is_file():
            die(f"Audio file not found: {p}")
        if p.suffix.lower() not in AUDIO_EXTS:
            die(f"Not a recognized audio file type: {p} (extensions: {', '.join(sorted(AUDIO_EXTS))})")
        audio.append(p)

    if not pngs and not pdfs and not audio:
        die("No PNG pages, PDF documents or audio files found to upload.")

    # Determine the target song: a new insert, or an existing --song-id.
    if args.song_id is not None:
        song_id: int | None = args.song_id
        song_name = args.name
        if song_name is None:
            data = run_query(
                endpoint,
                token,
                f"query {{ songs(filter: {{rowid: {{eq: {args.song_id}}}}}) {{ name }} }}",
            )
            rows = data.get("songs") or []
            if not rows:
                die(f"No song with rowid {args.song_id}.")
            song_name = rows[0]["name"]
    else:
        if not args.name:
            die("--name is required when inserting a new song (omit only with --song-id).")
        song_id = None  # Assigned after the insert below.
        song_name = args.name

    description = args.description
    if args.description_file:
        description = Path(args.description_file).expanduser().read_text(encoding="utf-8")

    song_fields = {
        "name": args.name,
        "interpreter": args.interpreter,
        "composer": args.composer,
        "arranger": args.arranger,
        "instrumentation": args.instrumentation,
        "style": args.style,
        "tempo": args.tempo,
        "key": args.key,
        "description": description,
        "is_favorite": True if args.favorite else None,
    }

    # Build the ordered upload list with each file's target name.
    items: list[tuple[Path, str]] = []
    for p in pngs:
        items.append((p, args.name_template.format(name=song_name, page=page_number(p), stem=p.stem)))
    for p in pdfs:
        items.append((p, args.pdf_name_template.format(name=song_name, stem=p.stem)))
    for p in audio:
        items.append((p, args.audio_name_template.format(name=song_name, stem=p.stem)))

    offset = 0
    if pngs:
        print(f"Found {len(pngs)} PNG page(s):")
        for p, n in items[offset : offset + len(pngs)]:
            print(f"  {p.name}  ->  name: {n!r}")
        offset += len(pngs)
    if pdfs:
        print(f"Found {len(pdfs)} PDF/LilyPond document(s):")
        for p, n in items[offset : offset + len(pdfs)]:
            print(f"  {p.name}  ->  name: {n!r}")
        offset += len(pdfs)
    if audio:
        print(f"Found {len(audio)} audio file(s):")
        for p, n in items[offset : offset + len(audio)]:
            print(f"  {p.name}  ->  name: {n!r}")

    if args.dry_run:
        if args.song_id is not None:
            print(f"\n[dry-run] Would attach files to existing song '{song_name}' (rowid {song_id}).")
        else:
            print("\n[dry-run] Would insert song:")
            print("  " + gql_object(song_fields))
        print(f"\n[dry-run] Would run: {args.airput} upload --dbid {args.dbid} --tablename files <{len(items)} files>")
        print("[dry-run] Would then set song_id + name on the uploaded files.")
        return

    # 1. Insert the song (unless attaching to an existing one).
    if song_id is None:
        insert_query = (
            "mutation { insert_songs(objects: ["
            + gql_object(song_fields)
            + "]) { returning { rowid } } }"
        )
        data = run_query(endpoint, token, insert_query)
        returning = data["insert_songs"]["returning"]
        if not returning:
            die("Song insert returned no row.")
        song_id = returning[0]["rowid"]
        print(f"\nInserted song '{song_name}' with rowid {song_id}.")
    else:
        print(f"\nAttaching files to existing song '{song_name}' (rowid {song_id}).")

    # 2. Record current max files rowid.
    data = run_query(endpoint, token, "query { files(order_by: {rowid: desc}, limit: 1) { rowid } }")
    rows = data.get("files") or []
    max_before = rows[0]["rowid"] if rows else 0

    # 3. Upload the files via airput (it sets filetype from each extension).
    sources = [source for source, _ in items]
    cmd = [args.airput, "upload", "--dbid", args.dbid, "--tablename", "files", *[str(p) for p in sources]]
    print(f"\nRunning: {' '.join(cmd)}")
    result = subprocess.run(cmd, env={**os.environ, "AIRSEQUEL_API_TOKEN": token})
    if result.returncode != 0:
        die(f"airput exited with code {result.returncode}.")

    # 4. Find the newly inserted files (any filetype) and update them.
    data = run_query(
        endpoint,
        token,
        "query { files("
        f"filter: {{rowid: {{gt: {max_before}}}}}, "
        "order_by: {rowid: asc}) { rowid name } }",
    )
    new_files = data.get("files") or []
    if len(new_files) != len(items):
        print(
            f"WARNING: expected {len(items)} new files but found {len(new_files)}. "
            "Matching the ones that were inserted by rowid order.",
            file=sys.stderr,
        )

    for (source, new_name), file_row in zip(items, new_files):
        update_query = (
            "mutation { update_files("
            f"filter: {{rowid: {{eq: {file_row['rowid']}}}}}, "
            f"set: {gql_object({'song_id': song_id, 'name': new_name})}"
            ") { affected_rows } }"
        )
        run_query(endpoint, token, update_query)
        print(f"  file rowid {file_row['rowid']}  ->  song_id {song_id}, name {new_name!r}")

    print(f"\nDone. View the song at: https://sheet-music.airsequel.app/songs/{song_id}")


if __name__ == "__main__":
    main()
