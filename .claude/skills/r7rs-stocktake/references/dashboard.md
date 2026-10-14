# The stocktake dashboard

The 2026-10-12 stocktake's dashboard is https://claude.ai/artifact/NdDhayQm12wh1sacxF9e91, an
Artifact of the Dashboard type. Its page is `assets/page.html` and its data the four files
`scripts/export_datasets.mjs` writes. Build or update one only when the user wants it, and ask
which: updating replaces what everyone with the link sees, while a new one keeps the old as it was.

## Making it

1. **A new one:** the Artifact tool's `quickstart` (intent "other") names the Dashboard type.
   Publish with its `type_url`, a `title` and `auto_open: "after_first_write"`, and follow the
   instructions that call returns. **An existing one:** `read` it first.
2. **Upload each data file as an asset**, one `publish` with `asset: true` per file: CSV and JSON
   files each go in a call of their own. Each upload answers with a `/_blob/<id>` url. Anyone who
   can open the dashboard can read them; say so to the user once.
3. **Write with one `ArtifactData` batch:**
   - `dash/meta` `{title}`;
   - `dash/params` `{cls: "call"}`, the class the first chart opens on;
   - one `datasets/<id>` per file, for `times`, `outcomes`, `columns` and `setup`. Each is
     `{title, description, source: {kind: "file", url, name}, updated: {at, by}}`;
   - `files/index.html`, as `{text}` holding `assets/page.html`. Pass it as a `file_path` to a JSON
     file containing `{"text": ...}`, not inline.

   An update pins each write with `if_version`.
4. **Replacing a data file:** upload the new one, `update` its dataset's `source` and `updated`,
   then delete the old asset once nothing names it.
5. **Hand over:**
   - a link to the dashboard;
   - that it is private until shared from its Share menu;
   - that each source's rows download as CSV from Sources.

## What the first one taught

- **The dashboard gives a blank CSV cell to the page as null, not as empty text.** A calculation
  that tested only for `''` read every blank as a time of 0. That made a log scale of NaN: bars and
  lines vanished and labels piled up at the left edge. The page treats `''`, null and undefined
  alike, and the standalone shell gives blanks as null to keep it honest.
- **The dashboard's stylesheet sets `svg { height: auto; max-width: 100% }`**, which overrides a
  chart's `height` attribute. The page sets each chart's height as a style.
- **Charts lay out by measured text.** They draw from their box's own width, and draw again when
  it changes or the dashboard's font arrives, through `sxWhenSized`.
- **To see a problem,** build the standalone page and run `scripts/check_page.mjs` on it: it is the
  same page on the same kind of data. Opening the dashboard itself to check it is for when the
  user asks, or the problem is there and not in the standalone page.
