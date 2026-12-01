# Rating hunks by importance

When the human asks you to triage a review, rate each hunk by how much it
needs their eyes. remax shows the rating on every hunk, and the reviewer
filters by it with `Space I` or `:importance`, so a large change set can
be read critical-first.

```sh
remax -C "$REPO" hunks --json
remax -C "$REPO" importance critical 9f2c41d07a,51be0c7e33
remax -C "$REPO" importance low 0d4e5f6a7b
```

`hunks --json` lists the hunks as the reviewer's session sees them (see
[Giving a tour](tour.md) for its shape); each hunk's `importance` is its
current rating, or `null` before you rate it. `importance LEVEL
ID[,ID...]` rates the hunks you name. It takes the same ref flags as
`hunks`, for a view other than the one the reviewer has open.

The levels, from least to most:

- `low`: mechanical or obviously safe. Renames, formatting, imports,
  generated code, test fixtures.
- `middle`: ordinary logic a reviewer should read but is unlikely to
  find trouble in.
- `high`: behaviour that matters, or code that is easy to get subtly
  wrong.
- `critical`: where a mistake costs the most. Security, money, data
  loss, migrations, concurrency, public interfaces.

Rate every hunk in one pass, so the reviewer's filter is not left
showing a hunk only because nobody rated it: a filter on `high` still
shows unrated hunks. Rating a hunk again replaces its level. A rating
belongs to the hunk's lines, so a line you edit loses it, as it loses
its verdict.

In the chat, say how many hunks you rated at each level, and name the
critical ones in a line each with why.
