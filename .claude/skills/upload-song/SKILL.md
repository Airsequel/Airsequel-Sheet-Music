---
name: upload-song
description: Upload a directory of sheet-music PNGs (00.png … xx.png, optionally with a readme) and/or audio recordings (mp3, m4a, …) as a new song to the Airsequel Sheet Music database, or attach audio to an existing song. Inserts the song metadata via GraphQL, uploads the files with airput, and links them to the song with human-readable names. Use when the user wants to add/import a song, a folder of scanned pages, or attach an audio recording.
---

# Upload a song to Airsequel Sheet Music

Adds a new song to the Airsequel Sheet Music database from a directory of page
images. The helper script `upload_song.py` does the heavy lifting; your job is
to gather the metadata and call it.

## Prerequisites

- `airput` must be installed (`which airput`).
- The API token must be exported as `AIRSEQUEL_API_TOKEN`. Never hardcode it in
  files or commits. If it is not set, ask the user to run:
  `! set -x AIRSEQUEL_API_TOKEN ast_...` (fish) and stop.
- Default database id is baked into the script (`--dbid` to override).

## Steps

Never ask the user for clarification. Figure out every value on your own from
the directory contents, filenames, and any readme, and proceed with the most
likely variant. The one exception is a missing `AIRSEQUEL_API_TOKEN`, which
cannot be derived (see Prerequisites).

Do not check whether the song already exists in the database. Treat every
upload as a new song. Only use the `--song-id` flow when the user explicitly
states the song already exists.

1. **Locate the directory.** Confirm the path the user gave contains page files
   named `00.png … xx.png`. List them to verify ordering.

2. **Gather metadata.** Look for a readme / `.md` / `.txt` / info file in the
   directory and read it. Extract whatever applies (don't invent values):
   - `name` (required) — the song title. If no readme and no obvious title,
     derive it from the directory name (clean up separators/casing).
   - `interpreter` — performing artist / band.
   - `composer` — who wrote the piece.
   - `arranger` — who arranged this version.
   - `instrumentation` — must be Title Case, e.g. "Piano", "Melody, Lyrics",
     "Guitar", "Big Band".
   - `style` — e.g. "Jazz", "Odd Meter (9/8)", "Pop".
   - `tempo` — e.g. "120".
   - `key` — e.g. "C", "Bb".
   - Use the remaining prose of the readme as the `description` (it is rendered
     as Markdown in the app). For long descriptions write them to a temp file and
     pass `--description-file` instead of `--description` to avoid shell escaping.

   If there is no readme, derive the `name` from the directory name and leave
   the remaining optional fields unset rather than asking for them.

3. **Run the upload.** Prefer a dry run first to show the planned file names:

   ```sh
   uv run .claude/skills/upload-song/upload_song.py <dir> \
     --name "Song Title" \
     --interpreter "Artist" \
     --composer "Composer" \
     --arranger "Arranger" \
     --instrumentation "piano" \
     --style "Jazz" \
     --tempo "120" \
     --key "C" \
     --description-file /tmp/song_desc.md \
     --dry-run
   ```

   Then run the same command without `--dry-run` to actually insert.

   Audio files in the directory (`.mp3`, `.m4a`, `.aac`, `.ogg`, `.oga`,
   `.opus`, `.wav`, `.flac`) are picked up automatically and attached to the
   song alongside the pages. You can also pass audio explicitly with `--audio`.

   PDFs and LilyPond sources (`.ly`) in the directory are attached as
   page-documents (named by `--pdf-name-template`, default `{name}`). The app
   renders them page by page (engraving `.ly` files in the browser). A song
   with several sources, e.g. scanned PNGs and a `.ly` transcription, gets
   buttons in the play views to switch between them; a `.ly` is shown by
   default.

4. **Report** the resulting song URL printed by the script.

## Attaching audio to an existing song

The database already holds songs without audio. To add a recording to one,
pass `--song-id` (skips the song insert) and the audio file(s). No PNG
directory is needed:

```sh
uv run .claude/skills/upload-song/upload_song.py \
  --song-id 123 \
  --audio ~/recordings/yesterday-live.mp3 \
  --dry-run
```

Audio files land in the same `files` table with `filetype` set from the
extension (e.g. `mp3`), and the app renders them with an `<audio>` player in
the song details view. Their `name` (used as the track label) defaults to
`{name} (audio)`; override with `--audio-name-template` (placeholders
`{name}`, `{stem}`). When `--song-id` is given without `--name`, the script
looks up the song's name for the template.

## What the script does

1. Inserts a row into `songs` via the GraphQL API and reads its `rowid`.
2. Records the current max `files.rowid`.
3. Runs `airput upload --dbid <dbid> --tablename files <pngs>` — this inserts each
   PNG into `files` with `name` = filename stem and `filetype` = `png`, but
   leaves `song_id` empty.
4. Selects the newly inserted files (rowid greater than the recorded max) and
   updates each with the new `song_id` and a human-readable `name`.

## Naming

Default file name template is `{name} {page}` (e.g. `Yesterday 00`,
`Yesterday 01`). `{page}` is the trailing number parsed from each filename
with its zero-padding kept (`07.png` → `07`), so names sort correctly.
Override with `--name-template`; available placeholders are `{name}`,
`{page}`, `{stem}`.

If the pages are several instrument parts of the same song, keep them in one
song and end the names of all its pages with the part (`C`, `Bb`, `Eb` or `F`,
optionally with a clef) before the page number, e.g. `Blues 1 Bb 1`,
`Blues 1 Eb 1`, `Doxy C (Bass Clef) 1`. The play views then show a button
per part.

## Notes

- The schema: `songs(name, interpreter, composer, arranger, instrumentation,
  style, tempo, key, description, is_favorite)` and
  `files(name, filetype, content, song_id)`.
- GraphQL endpoint: `https://www.airsequel.com/dbs/<dbid>/graphql`.
- If the script warns that the number of new files differs from the number of
  PNGs, another upload may have run concurrently — check the `files` table.
