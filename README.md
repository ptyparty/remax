<p align="center"><img src="docs/remax.svg" alt="A glowing eye in a steel ring, its iris half green and half copper like the two sides of a diff" width="160"></p>

<h1 align="center">remax</h1>

Hunk-by-hunk code review with the **whole file on screen**: edit it
**in place** with modal keys in whichever flavor your fingers already
know — helix, vi, or emacs — and record per-line, content-keyed verdicts
that survive rebases.

![remax reviewing a commit mid-rebase while native Claude answers in the thread](hero.gif)

*A commit-by-commit review in a komux tab. The reviewer flags a line, and
native Claude reads the note, fixes the file and answers in the thread
while remax follows along.*

## Setup

remax builds with GHC and cabal, from [ghcup](https://www.haskell.org/ghcup/),
and a C and C++ compiler for its vendored tree-sitter grammars.

```sh
cabal build exe:remax
ln -s "$(cabal list-bin exe:remax)" ~/.local/bin/remax   # puts `remax` on PATH
remax setup --yes                                       # teaches Claude Code to work with your reviews
```

`remax setup` lists remax's skill for Claude Code and whether it is
linked into Claude's config. `--yes` links it to this checkout, so it
follows the checkout as you update it, and `--remove` takes it out
again.

Prebuilt Linux binaries are on the rolling
[`latest` release](../../releases/tag/latest): download
`remax-linux-x86_64` and `chmod +x` it. A downloaded binary has no
checkout to link the skill from, so copy `skills/remax-review` into
`~/.claude/skills/` yourself.

With Nix, the flake builds remax without ghcup and ships the skill in
`share/remax/skills`:

```sh
nix build github:ptyparty/remax
```

It provides `packages.<system>.default` and `overlays.default`. Like a
downloaded binary, a Nix build has no checkout for `remax setup`, so link
`share/remax/skills/remax-review` into `~/.claude/skills/` yourself.

## Use

```sh
remax                 # review everything uncommitted (working tree vs HEAD)
                      #   in a directory of checkouts rather than a repo, opens
                      #   the first and offers the rest to :repo
remax --base REF      # review the working tree against any ref
remax --branch        # against the merge-base with the mainline (whole branch)
remax --ref REF       # review REF itself, read-only, without checking it out
                      # (against --base BASE, or its merge-base with the mainline)
remax --pr N          # review pull request N read-only, fetched through gh
remax --unstaged      # working tree vs index
remax --untracked     # new files only, reviewed as pure additions; ordinary
                      #   reviews already include them (:set untracked 0 to stop)
remax forget          # forget verdicts under the current directory (asks first), and from a repository's root its tours and their snapshots
                      #   in a folder of checkouts, reaches all of them;
                      #   notes under the path are deleted, or archived
                      #   with archive-notes = 1
remax notes --json [--retired]
                      # every open note in the store and every archived one,
                      #   with its posts and where it was written; --retired
                      #   lists only the archived ones (see Retired notes)
remax list [--json]   # flagged/questioned punch list for this repository,
                      #   compact for agents; --json prints it whole
remax show ID         # one conversation whole; any unique id prefix works
                      #   a leading space on a line means a remark on code the
                      #   change never touched, not feedback on the change
remax list --wait     # ... but block until it changes, so an agent can wait
                      #   on the reviewer rather than ask again on a timer
       --state FILE   #   measured from what you last saw, not from now, so a
                      #   change while you were busy is not missed
remax watch           # what awaits the agent, then a block each time that
                      #   changes, for a Monitor tool to make events of; holds
                      #   the header mark while it runs
remax watch --wake    # for a Claude in komux: what awaits it now, then each
                      #   later block handed to it as a message, so it can end
                      #   its turn and wait for free; --stop ends it
remax watching        # hold a mark in the session's header for as long as this
                      #   runs: working while the agent is busy, watching while
                      #   it is blocked on you, gone seconds after it dies
remax reply ID TEXT   # agent posts in a conversation; shows live in the session
remax comment HUNK TEXT  # agent proposes a GitHub comment you take with Enter
remax move ID --pr N  # agent files a draft comment under pull request N
remax guide [PAGE]    # a page of the agent's guide; index links to the rest
remax setup [--yes|--remove]  # list, link or remove the skill in Claude's config
remax -C DIR ...      # any of the above, as if started in DIR
```

The buffer on screen is always the working file — editing edits the real
file — so the mode picks the *base* the diff decorates against. (There is
deliberately no index-vs-HEAD mode: with a directly editable buffer,
reviewing an index that differs from the worktree isn't coherent.)

## Persistent by design

remax is built to be left open all day in a pane. The change set follows
your git activity on its own: commit from your shell and the reviewed
hunks leave the screen; when everything is settled the session shows an
"all clear" idle screen instead of exiting, and the next edit anywhere in
the repository wakes it. The CLI flags above are just starting values —
`:base`, `:mode`, and friends switch the view from inside. Verdicts are
keyed by line content, so they survive commits, rebases, and reloads; a
line that changes after being reviewed comes back as pending by itself.

Watching costs one inotify instance per session, and that is a scarce
per-user kernel resource — stock `fs.inotify.max_user_instances` is 128,
and a desktop with a few editors and sync clients running can hold every
one of them. When there is none left remax does not refuse to start: it
falls back to polling once a second, carries a `⚠ poll` badge in the
status line for the rest of the session, and tells you the fix on the way
in:

```sh
sudo sysctl -w fs.inotify.max_user_instances=512   # /etc/sysctl.d/ to keep it
```

While polling, git state and the file on screen are followed; an edit to
another file is picked up when you visit it.

## The screen

- Header: one quiet row over a hairline. On the left, the branch you're
  on (or `detached`) and the sha and subject of the commit HEAD is at
  (`Space c` shows the full message); during a rebase the same place
  holds the rebase bar (step, sha, subject), because it answers the same
  question. On the right, the hunk and file position, the pending count
  and whatever is going on (`following edits`, a tour stop, a job).
  The mode and current file (`uncommitted › src/coupons.ts`, or
  `PR #12 › src/coupons.ts`) go in the terminal title, which komux shows
  on the pane's header strip; outside komux they also lead the row.
- Tray (left, `Tab` collapses): hunks grouped by file, with per-hunk
  marks — `·` pending, `✓` reviewed, `!` flagged, `?` questioned. The
  tool starts in **pending-only** mode: fully *reviewed* hunks fold under
  their file line — the file's progress meter (`▰▰▱ 2/3`) keeps the
  count — and `]`/`[` skip them; flagged and
  questioned hunks still count as pending — they need another look — so
  they stay listed and navigable. `Space p` cycles the walk: pending hunks →
  only hunks with an **outstanding change request**: a flagged or questioned
  line, or a conversation nobody has resolved yet, so `]`/`[` jump straight
  between the things still waiting on someone → the **tour**, when an
  agent has posted one (see *Working with agents*) → every hunk;
  `:walk pending|unresolved|tour|all` names one outright.
  When an agent has rated the hunks by importance (see *Rating hunks by
  importance*), each tray row carries a bar after its mark — `▁` low,
  `▃` middle, `▅` high, `▇` critical. In the body the level sits
  between two arrows on a row above the hunk (`↓ critical ↓`), and the
  divider along the
  changed lines of every hunk but the current one takes the level's
  colour. `Space I` narrows the walk
  further, on top of whichever walk is on: critical only → high and
  above → middle and above → any. A tour keeps every one of its stops
  and picks the filter back up when you leave it. Hunks nobody rated stay in either
  way, so a partial rating never hides work. `:importance
  critical|high|middle|any` names a level outright, so pending critical
  hunks are `:walk pending` with `:importance critical`.
  The current hunk always shows either
  way. `{` / `}` scroll the tray; it auto-centers on the current hunk
  when you jump. Long paths compress like `s/R/Quote.hs` so the file
  name always survives.
- The tray/body divider (thin `▎`, in the theme's hairline colour) runs
  the full pane height and doubles as the current-hunk indicator: across
  the current hunk's rows it widens to a half-block `▌` in the highlight
  color, so the hunk's extent reads at a glance. Next to it, a status
  column (`!` flagged, `?` questioned, `✓` reviewed, `•` pending — the
  cursor's row washes this cell's background dark gold while the glyph
  keeps its own color, so the line you're on still shows its verdict)
  and absolute line numbers — position and review state are always both
  visible. Removed lines have no number, keeping the numbering honestly
  absolute.
- Body: the whole file, scrollable, syntax-highlighted by **tree-sitter**
  (picked by extension, or by the **shebang** when there isn't one — so
  `scripts/build` highlights as bash on the strength of its first line,
  and `#!/usr/bin/env -S bash --norc` names bash rather than env)
  in **Harbor**, the theme remax ships with (see `theme` under
  *Configuration* to follow your helix theme or name another). Themes
  are helix themes, `inherits` followed and palette resolved; the chrome
  takes its surfaces from the theme's `ui.*` scopes, so another theme
  still looks of a piece. Harbor and the jellybeans base theme are
  embedded in the binary, so an `inherits = "jellybeans"` chain resolves
  even with no helix runtime on disk (AppImage installs mount theirs
  only while helix runs); other parents are found in
  `~/.config/remax/themes`, via `$HELIX_RUNTIME` or in the usual helix
  theme directories. Colors render as exact 24-bit values when
  `COLORTERM` says the terminal can (the same signal helix trusts) —
  otherwise the terminal's palette approximation applies. Hunks are decorated in place by a live diff
  against the base: removed lines float inline in their own syntax
  colors (a muted rose for files with no grammar), and reviewed lines
  keep their full syntax colors on the plain background.
  Lines still waiting on a verdict sit on a green wash when added and a
  red one when removed (the words that changed inside them a shade
  deeper), flagged lines on an orange one and questioned lines on an
  amber one, all light enough that the syntax colors read through — so on a re-review the
  eye lands on what still needs attention without reading the gutter.
  Accepting lines gives them a brief green glow that fades into the
  plain background over a quarter of a second, and the progress meters
  in the status line and the file's tray row glow with it — so the
  reward is on screen even when the jump lands in another file
  (`settle = 0` turns it off).
- Status line: a mode pill (` NOR ` / ` INS `), the top-level
  declaration the cursor is inside, the overall progress meter
  (`▰▰▰▰▱▱▱▱▱ 4/9`), transient messages, and the keys worth knowing
  right now on the right, each key bright and its label dim. The tray shows each hunk's enclosing
  declaration next to its line number, so hunks read as "which
  function", not just "which line". (Both use the column-zero heuristic
  the hunk splitter trusts; a tree-sitter-exact version can come later.)

## Keys

Normal mode:

| key | action |
|---|---|
| `h j k l` / arrows | move (collapses the selection, helix-style) |
| any prefix | `g`, `m`, `Space` and `Ctrl-x` put what they are waiting for in a box in the bottom-right corner, so the keys are on screen rather than in your head. `m`'s box is its own dispatch table, so it cannot describe itself wrongly. `f`/`t`/`r` have none — they take any character, and "type a character" is not worth a box |
| `w b e` | word motions — **the crossed span becomes the selection**, so `wc` is "change word", `ed` is "delete to word end" |
| `f F t T` + char | find / till a character (forward / back, across lines) — the crossed span becomes the selection |
| `gh gl gs` / Home End | line start / line end / first non-blank — on a long line the view scrolls horizontally to follow the cursor (gutter stays pinned); `gh` brings it home |
| `gg ge` | file start / file end (`:N` on the command line for a particular line) |
| `ga` | goto the alternate file (also `Space a`) |
| `gR` | the other hunks in the change set that mention the name under the cursor (also `Space m`, `:uses NAME`) — see `Space m` below |
| `v` | extend mode: every motion grows the selection; `;` collapses |
| `x` | select line, repeat to extend |
| `X` | select the current hunk — the review-unit object: `X r` reviews what you just saw selected, `X d` deletes it, `X >` indents it |
| `%` | select the whole file |
| `mm` | jump to the other half of the pair under the cursor |
| `ms<c>` | surround the selection: `ms(`, `ms"`, `ms{` — either bracket names the pair |
| `md<c>` / `mr<a><b>` | delete the surrounding pair, or swap it for another: `md(`, `mr({` |
| `mi<c>` / `ma<c>` | select inside / around the enclosing pair — brackets, `"`, `'`, `` ` ``, and `w`/`W` for the word under the cursor. Composes with the verbs: `miw` then `ms(` wraps the word, `mi(` then `d` empties the parens |
| `d` / `c` | delete / change the selection (char-wise or line-wise; or the char under the cursor) |
| `i a I A o O` | enter insert — editing is just editing |
| `~` | toggle case of the selection (or the char under the cursor) |
| `>` / `<` | indent / unindent the selected lines (2 spaces; blank lines untouched; selection survives for repeats) |
| `J` | join the selected lines (or current + next), comment-aware: joined lines shed their own comment leaders |
| `Q` | reflow to 80 columns, comment-aware: the selection, or the same-prefixed paragraph around the cursor, keeping indentation + comment leader (`--`, `-- \|`, `//`, `#`, `;;`…) on every line |
| `r` + char | replace every character of the selection (or under the cursor) with that character, helix-style |
| `u` | undo |
| `y` | yank the selection (or cursor cell) — line-wise for `x` selections; the yank slot is session-wide, so paste works across files (and the note popup), and it goes to the **system clipboard** too |
| `p` / `P` | paste after / before: whole lines below/above for a line-wise yank, after/at the cursor otherwise; the paste is selected. Pastes the **system clipboard** when it holds something copied outside the session, the yank slot otherwise |
| `Space` | menu (helix-style infobox): `⏎` accept, `!` flag, `q` question, `x` select the hunk (all four also live on their own keys here, and are the *only* way to reach them in the vi keymap), `f` file picker, `b` open files, `t` project tree, `e` `$EDITOR` here, `p` walk filter (pending / unresolved / all), `I` importance filter (critical / high+ / middle+ / any), `w` cycle ignore-whitespace (off, all, indentation only), `G` leave out or review generated files, `u` resolve or unresolve the thread, or resolve the note here, `U` unmark: take the verdicts off the selection (or the cursor's line), `h` make the hunk under the cursor the current one, `a` bounce to the alternate file (the one before the last file jump, hunk restored), `/` project-wide search, `m` the hunks that mention the name here, `c` full message of the commit under review, `i` [recent feedback](#recent-feedback) |
| `.` | repeat the last insert session (the entering command plus what was typed), helix-style — `c`-fix-`Esc` then `.` applies the same change at the cursor |
| `Enter` | **accept the selection as reviewed** — a selection is required, so what you accept is always visibly highlighted (`X Enter` for the hunk you're looking at). Landing on a hunk selects its first line still needing attention, and accepting a single line selects the hunk's next line without a verdict, so repeated `Enter` walks a hunk line by line. Completing a hunk jumps to the next pending one |
| `Shift-Enter` | **accept the whole hunk**, as `X Enter` does, in every keymap. Most terminals send the same byte for `Shift-Enter` as for `Enter`; remax reads the kitty and `modifyOtherKeys` forms when the terminal sends them, and `Alt-Enter` always works |
| `!` / `?` | flag-to-return-to / question — the selection's lines, or the cursor's line with none (`X !` for the whole hunk). The note popup opens immediately for the reason (`note-on-flag = 0` in the config turns that off); discarding it (`Ctrl-c`, `C-c C-k` in emacs, or `Esc` from its normal mode) cancels the mark as well, since the verdict has not been explained yet — save an empty note to keep the mark without one. Like `Enter`, a single-line mark then selects the hunk's next line without a verdict, and finishing the hunk jumps to the next one; that move waits until the popup closes, and never happens if the mark is cancelled |
| `]` / `[` | next / previous hunk, crossing file boundaries |
| mouse wheel | three lines at a time: moves the cursor in the body (so the view follows as it does for `j`/`k`), scrolls the tray over the tray, and steps a picker or popup one row |
| `/`, `n` / `N` | search the file (literal, helix-shaped: the match becomes the selection); repeat forward / back, wrapping |
| `Space /` | project-wide search (`git grep` behind the picker; also `:grep TEXT`; in `:ref` and `:commit` mode it searches the reviewed commit rather than the working tree): type, pick a hit, Enter jumps to the file and line with the match selected — and `n`/`N` then walk the **hit list across files** without re-searching (a fresh `/` or `*` returns them to in-file duty). The results box stretches to the pane width so lines keep their context |
| `Space m` | the other hunks in this change set whose changed lines (`+` or `-`) mention the selection (single-line) or the identifier under the cursor, as a whole word, so `foo` skips `fooBar`. One hit jumps straight to the line, with the name selected when the line is an added one; several open a picker of `path:line  mark  declaration  ·  line`, filtered as you type, and more than 200 are cut off with a `+` on the count. Either way it is an investigation move: `'` returns to the hunk under review, and `ga` goes back when the jump changed files. It reads the change set already loaded, so it works the same in `:ref` and `:commit` mode |
| `:` | the command line — see below |
| `*` | search for the selection (single-line) or the identifier under the cursor — primes `n`/`N` and jumps to the next occurrence |
| `'` | jump back to the hunk under review — **global**: review-flow navigation (`]`/`[`, auto-advance, `Space h`) drops the anchor there, and investigation moves (pickers, `Space /`, `ga`, `:open`) don't touch it, so wandering off to check something always has a way home |
| `E` | suspend and open `$EDITOR` (hx-aware: helix gets `file:line`, classic editors get `+line`) on the current file at the cursor's line; the session reloads whatever you changed when you return |
| `)` / `(` | next / previous file — browsing moves (`)`/`(`, `ga`, pickers) keep each file's own cursor position, so coming back finds it where you left it |
| `Ctrl-p` | fuzzy file finder over the whole repository (tracked + untracked); type a subsequence, Enter opens, Esc closes |
| `Tab` | collapse / expand the tray |
| `{` / `}` | scroll the tray |
| `:q` | quit (prints the pass summary and punch list) — bare `q` is deliberately unbound, reserved for the future |

During a rebase the status line and header carry the rebase state; all
normal review keys keep working at every stop.

Jumping to a hunk parks the cursor on its first line still needing
attention. The cursor roams freely without changing the current hunk:
`Space h` makes the hunk it's standing in the current one, and a
selection-less hunk verb (`X`, `!`, `?`) refuses when the cursor isn't
inside the current hunk, rather than acting on one out of view — the
refusal names `Space h` as the way to move the current hunk to where you
are. A session opens on the
first hunk nothing has been said about yet, and auto-advance walks the
same way: fresh hunks first,
circling back to the flagged and questioned ones only when nothing
unvisited remains. Splitting never severs a block comment — a blank
line inside `{- -}`, `/* */`, or `<!-- -->` is prose, not a boundary,
and cut points avoid the middle of comment runs. Oversized hunks (>20 changed lines) split automatically, in
three tiers: always at function boundaries (a blank changed line
resuming at column 0) — and never re-merged across one, however small
the functions; within a function, anything over `piece-max` lines splits
at its interior blank lines, with pieces under `piece-min` merging
forward; a blankless slab still over the cap cuts at its least-indented
line. All three knobs live in the config file. Content-keyed
verdicts are indifferent to where the boundaries fall.

Insert mode: type, Enter, Backspace, Del, arrows, paste; `Esc` returns to
normal mode and **writes the file to disk**. Normal-mode edits that don't
enter insert (`d`, undo) write immediately; ones that do (`c`, `o`)
write when insert exits. There is no explicit save and no dirty state in
normal mode — what you see in normal mode is what's on disk.

## The system clipboard

Copying reaches it and pasting reads it, in every keymap, with no keys to
learn: `y` (vi's `y`/`yy`/`Y`, emacs's `M-w`) puts the text on the system
clipboard as well as the session's own yank slot, and `p`/`P` (emacs's
`C-y`) paste the clipboard when it holds something copied outside the
session, the yank slot otherwise.

**Deletes never touch it.** `d`, `x`, `c` — and vi's registers, which
fill on delete so that `dd` then `p` moves a line — stay session-local,
so ripping a line out of a file cannot clobber what you copied from a
browser. Emacs's `C-w` and `C-k` are cuts by the same reasoning; `M-w` is
the copy.

The route is picked once at startup: `wl-copy`/`wl-paste` on Wayland,
`pbcopy`/`pbpaste` on macOS, `xclip` or `xsel` on X11 — and with no
helper (or no display server at all, which is what an ssh session looks
like) copying falls back to **OSC 52**, the escape sequence the terminal
itself forwards, so a yank still reaches the clipboard of whatever
machine you are sitting at. That route is write-only: terminals that
implement the read side almost all disable it, since it would let
anything on the far end of a pipe read what you last copied. Pasting
there falls back to the session slot, and a paste with nothing in either
place says which of the two reasons applies.

Terminal paste (`Ctrl-Shift-V`) is unaffected — bracketed paste has
always worked in insert mode, and in normal mode `p` is the answer.

## Vi keys

`keys = vi` in the config (or `:set keys vi`, live — `vim` works too)
swaps the buffer to vi's grammar: the operator comes first and waits for
its motion, which is the mirror image of the helix layer rather than a
second editor. The verbs underneath are the same ones the helix keys
drive; only the order of the keystrokes changes.

| what | keys |
|---|---|
| operators | `d` `c` `y` `>` `<`, and `gu` / `gU` / `g~` for case — over any motion (`dw`, `d$`, `dfx`), doubled for the line (`dd`, `cc`, `yy`, `>>`), with counts on either side (`d2w`, `2dd`) |
| text objects | `iw aw iW aW ip ap` and the pairs `i( a( i{ a{ i[ a[ i< a< i" a" i' a'` (`ib`/`aB` alias the brackets) — so `ciw`, `di(`, `ya"` all work |
| motions | `h j k l`, `w b e` / `W B E`, `ge` / `gE`, `0 ^ $`, `gg` / `G` (with a count: `23G`), `f F t T` with `;` / `,`, `%` to the matching bracket |
| shorthands | `x X D C s S Y`, `p` / `P`, `J`, `r`, `~`, `u` / `Ctrl-r`, `.` — `y` reaches the system clipboard, `d`/`c` fill the unnamed register only |
| insert | `i a I A o O`; `Esc` returns to normal mode and writes the file, as everywhere else |
| visual | `v` char-wise, `V` line-wise; motions extend, an operator acts on what is highlighted |
| searching | `/` forward and `?` **backward** — the prompt wears the sigil it opened with, and `n` / `N` repeat along that grain. `*` / `#` take the word under the cursor either way; `Space m` lists the other hunks mentioning it |

The review verbs move behind the `Space` leader, the way the emacs
keymap puts them behind `C-c`: `Space ⏎` accept, `Space !` flag,
`Space q` question, `Space x` select the hunk. Everything else on the
`Space` menu is unchanged, and the note popup gets vi keys too.

What keeps its remax meaning is **structural navigation** — `]` / `[`
hunks, `)` / `(` files, `{` / `}` the tray, `'` back to the hunk under
review (nearly what vi's `''` does anyway), `Tab`, `Ctrl-p`, `:`. That
is the tool's own vocabulary rather than the editor's; vi's sentence and
paragraph motions are the price. Everything else in the buffer is vi's:
`?` searches backward, `X` deletes leftward, and `E` is the WORD motion
(`Space e` opens `$EDITOR` here).

Not implemented, and unlikely to be: registers (`"a`), marks and the
jumplist, blockwise visual (the selection model is char- or line-wise
only), and `R` replace mode.

## Emacs keys

`keys = emacs` in the config (or `:set keys emacs`, live) swaps the
buffer to modeless emacs editing: printable keys self-insert and write
through on every edit. `C-f/b/n/p` and arrows move, `C-a`/`C-e` line
ends, `M-f`/`M-b` words, `M-<`/`M->` file ends; `C-space` sets the mark
and the region is the selection the review verbs consume; `C-w`/`M-w`
kill/copy the region (`M-w` also reaches the system clipboard; the cuts
do not), `C-k` kills to end of line, `C-y` yanks,
`C-_` (aka `C-/`) undoes, `C-g`/`Esc` clears the mark. `M-x` opens the
command line, `C-s` the search prompt. Review verbs live behind the
`C-c` prefix with the same letters as the helix keys — `C-c Enter`
accept, `C-c !` / `C-c ?` flag/question, `C-c x` select hunk,
`C-c ]`/`C-c [` hunks, `C-c p` walk filter, `C-c I` importance
filter, `C-c f` files, `C-c i`
recent feedback, `C-c m` the other hunks mentioning a name — and
`C-x C-c` quits, `C-x C-s` saves (edits already write through). The
note popup keeps its modal keys in either keymap. Popups and dialogs
that other keymaps cancel with `C-c` cancel with `C-c C-k`, since `C-c`
stays a prefix there too.

## The : command line

| command | action |
|---|---|
| `:base` | pick the base out of the history: a picker over this branch's own line of development (`--first-parent`: a merge is one row, and what it brought in stays out) in aligned columns — short sha, how long ago, what points there (`HEAD -> main`, `tag: v1.0`), subject — with `HEAD` and `branch` on top. Type to filter on any of it, including a name too long to fit on screen, `⏎` reviews the working tree against the row you land on, and whatever you're reviewing against now is marked `← current`. Any commit reachable from HEAD is a legal base, so `:base SHA` still names one the picker leaves out. In a pull request it lists the pull request's history instead; see [Reviewing a pull request](#reviewing-a-pull-request) |
| `:base REF` | review the working tree against REF (any commit-ish). While reviewing a ref, a branch name means where the ref forked from that branch, as `--ref REF --base BRANCH` does |
| `:base branch` / `:branch` | against the merge-base with the mainline — the whole branch diff, fixes land at the tip |
| `:ref` | pick a branch to review without checking it out: the session reads that ref's files instead of the working tree and refuses every edit, so an agent can keep working on whatever is checked out. The branch's own merge-base with the mainline is the base until `:base` says otherwise, and the view follows the branch as commits land on it. Verdicts record the ref and the tip they were made at, and `remax list` reports both so the agent knows where to look. The first row, `working tree`, is the way back; so is `:mode tree`, and both restore the base you had before |
| `:ref REF` | the same, naming the ref |
| `:commit` | review one commit: a picker over every branch, remote branch and tag, newest first. `⏎` on a ref unfolds the commits it adds over the mainline beneath it (the mainline itself unfolds to its recent history); `⏎` on a commit reviews that commit against its parent, read-only, the same way `:ref` does. A merge asks which parent |
| `:commit REF` | the same, naming the commit (any commit-ish, so `HEAD~2` and tag names work). A branch name stays symbolic, so the review follows the branch when an agent amends or adds to it |
| `:message` | the full message of the commit under review, as `Space c` shows it |
| `:importance LEVEL` | show only hunks an agent rated at least `critical`, `high` or `middle`, and the unrated ones, alongside the walk; `any` lifts it, and a bare `:importance` cycles as `Space I` does |
| `:walk tour` | follow the tour an agent posted for this view (see *A guided tour*); `]`/`[` step through it and the header counts the steps |
| `:go TARGET` | go to a hunk (by the id `remax hunks` prints, or a prefix of it), a conversation (by id or prefix), `PATH[:LINE]`, `tour N`, or a surface: `tour` (the stop list), `pr` or `feedback`. A word that names more than one thing says so instead of guessing; `'` comes back |
| `:highlight [PATH:]LINE[-LINE]` | go to those lines and light them up, over any verdict wash, until you leave the file, press Esc in normal mode or something else is highlighted; a bare `:highlight` clears it |
| `:tour` / `:tour N` | get back on the tour: `:tour` returns to the stop you last visited (or the one under the cursor, or the first), `:tour N` jumps to stop N. Either way the walk follows the tour again |
| `:tour list` | the tour's stops in a popup, as `Space T` (`C-c T` in emacs) opens it: each stop's title, its note and the files it covers; `⏎` goes to the stop. With no tour on this view it lists every tour, as `:tours` does |
| `:tour show NAME` | open the tour with that name, as picking it in `:tours` does, switching repository and view if it needs to; ponpoko sends it through `remax do` to open the tour a strand links to |
| `:tours` | every tour kept for this repository, by name, view and age; `⏎` opens the tour's view and starts it at the first stop |
| `:tour play [SECONDS]` | play the tour from here: visit each of its hunks that has no verdict yet, in tour order, staying SECONDS on each (by default longer on bigger hunks, from 3 to 30 seconds). `Esc` or `q` stops it and says where; any other key stops it too and then does what it does. `:tour stop` stops it as well, and an agent can start or stop it through `remax do` |
| `:tour ask [TEXT]` | ask the agent watching this review for a tour of the view you have open, with TEXT as the brief ("schema changes first"). The request shows up in the agent's `remax list`, wakes a `remax watch` or `list --wait`, and carries the exact ref flags for the view, so the tour lands where you are looking |
| `:follow` | follow edits, which is on when remax starts; `:follow`, `Space F` and `C-c F` in emacs toggle it: whenever a file in the working tree changes on disk the session takes you to the first line that changed, and a file that newly joins the change set is opened at its first hunk. The header says `following edits` while it is on. Nothing moves you while you are typing or a popup, prompt or menu is open |
| `:mode head` / `:mode unstaged` / `:mode untracked` | the classic change sets; `:mode tree` returns to the working tree |
| `:rebase [REF]` | start a commit-by-commit review pass (below) |
| `:continue` | fold this stop's edits into the stopped commit and advance — *everything* dirty at the stop counts, including edits made through `$EDITOR` or by an agent, since the stop started clean |
| `:abort!` | abort the rebase (`:abort` asks first) |
| `:amend` | open the commit message of the commit under review (HEAD; the stopped commit mid-rebase) in the popup editor — `⏎` in its normal mode amends. Outside a rebase the session's edits fold in with it; at a rebase stop the amend is message-only (`:continue` owns the folding). At a conflict stop, where git has not made the stopped commit yet, the edit sets the message that `:continue` commits. Each paragraph and list item of the body opens as one soft-wrapped line and is wrapped at 72 columns when the message is written; the subject line and trailers are left as typed |
| `:unnote` / `:resolve` | resolve the whole conversation on the same target; the note leaves the session; with `archive-notes = 1` it stays in the store, retired |
| `:resolve all` | sweep every **answered** conversation in the repository — any thread or note whose newest post isn't yours is retired (notes follow `archive-notes`); conversations awaiting an answer stay |
| `:accept PATH` | mark every hunk under a directory (or in one file) reviewed — the bulk verb for generated code; matching is by path component |
| `:open PATH` / `:close` | open any repository file in the session / drop it again |
| `:repo` | switch which repository the session is looking at (also `Space R`, or `:repo NAME`). Start remax in a directory that *holds* checkouts rather than being one — a story directory of worktrees, say — and it opens the first and offers the rest here, with each row's branch and state (`clean`, `3 changed`, `rebasing 2/7`, `CONFLICT`) so you can see which one wants you. Your place in a repository is remembered, so leaving one mid-rebase and coming back lands you on the same hunk with the rebase still in progress — that state lives in `.git` and is read back on arrival, while buffers are re-read from disk, since the reason you stepped away may well have been to let an agent work there |
| `:files` | the file finder (also `Ctrl-p`, `Space f`) — every file on one level, best match first. It is the same dialog `:tree` opens, in its flat mode, so it carries the same status letters, `+N −N` and review meters, and a file expands into its hunks here too. `↹` switches to the tree without losing your filter or your place |
| `:tree` | the project tree (also `Space t`): every file in the repository, with git's status letter and `+N −N` per file in the same green and rose the body uses, directory rollups so a folded directory still shows its weight, and the review meter for files the session has hunks for. `→`/`←` fold — a directory into its files, **a file into its hunks**, which arrive with the tray's own `· ! ? ✓` marks, line numbers and enclosing declarations. `⏎` expands a directory, jumps to a hunk, or opens a file. Typing **narrows the tree in place** rather than flattening it: matching files survive, and the directories holding them survive and open themselves. Deleted files appear here — with `D` and their removed count — even though the change set itself cannot show them |
| `:N` | jump to line N of the current file, clamped to its ends — the cursor moves, the hunk under review and the `'` anchor don't |
| `:edit [PATH]` | suspend into `$EDITOR` at the cursor (or on PATH) |
| `:checkout` | switch branches — a picker over local branches in the same columns (branch, how long ago, the tip you'd land on, subject), most recently committed first with `← current` marked; `⏎` checks out. `:checkout NAME` skips the picker. Refused mid-rebase |
| `:pr` | open a pull request of the repository this checkout belongs to — a picker over its open pull requests (number, author, title, age, CI, your review state and then anyone else's approvals or requested changes, a `draft` mark, and `← open` on the one under review); `⏎` opens the row on its [PR view](#the-pr-view). `:pr N` skips the picker; `:pr commits` walks its commits, `:pr edit` opens it for editing in a worktree of its own and `:pr review` returns to the read-only head. See [Reviewing a pull request](#reviewing-a-pull-request) |
| `:ready` | mark the open pull request ready for review |
| `:draft` | convert the open pull request to a draft |
| `:feedback` | the [recent feedback](#recent-feedback) popup, as `Space i` opens it |
| `:q` | quit |

The command line completes itself: a bare `:` lists every command with
a one-line description, typing narrows the menu, and `Tab` /
`Shift-Tab` cycle completions — command names first, then that
command's arguments (refs for `:base`/`:rebase`, files for
`:open`/`:edit`, directories for `:accept`, modes for `:mode`). A bare
number isn't a command name at all — it reads as a line address, and the
menu says which line it will take you to.

A file opened by hand arrives with zero hunks (it reviews against its
own content at open time), stays pinned across git refreshes, and any
edits you make to it decorate as hunks like everything else. Note
conversations render inline under the block they annotate — your posts
as `└ ≡ …`, everyone else's as `↪ name · …`, oldest first — and hunks
carrying one show `≡` in the tray.

Every base or mode switch closes the current review pass and opens a new
one, so pass history records what was reviewed against what.

## Reviewing a branch commit by commit

`:rebase` (optionally `:rebase REF`) runs `git rebase --exec false` from
the merge-base: the failing exec pauses the sequencer after **every**
commit, and the session follows along — the header shows
a full-width bar with the step, sha, and whole subject (`Space c` or
`:commit` pops the full message — author, date, body), the hunks are
that commit's changes, and any
edit you make lands in *that commit* when `:continue` amends and
advances. A conflict stop is labeled `CONFLICT`; resolve it in the buffer
and `:continue`. This is the surgical alternative to the ambient
`:base branch` view (where fixes land at the branch tip).

The session never runs git on its own — those six commands (with
`:checkout`) are the only mutation points, each one explicit. A seventh
git action, the fetch behind `:pr` and `--pr`, writes only under
`refs/remax/pull/` and moves none of your branches. The awareness half works with zero
commands too: drive `git rebase --exec false`, `--continue`, `--abort`
from your shell and the open session tracks every stop.

## Reviewing a pull request

`remax --pr N`, `:pr N` or a row of the `:pr` picker opens pull request N
of the GitHub repository this checkout belongs to, on its [PR view](#the-pr-view); `Esc` goes on to the diff. Your own pull request opens in feedback mode when its branch is checked out. Every other pull request opens read-only, and on your own the status line says `:pr edit opens it in a worktree`. remax asks `gh` for
everything and keeps no token of its own: `gh repo view` names the
repository, cached per `origin` URL and asked again when the remote
changes or GitHub no longer knows the pull request there. The session
fetches the pull request's head into `refs/remax/pull/N/head` and the
base into `refs/remax/pull/N/base`, which it then points at the
merge-base, so the diff is the one GitHub shows.

The review is read-only, like `--ref`. The git bar becomes the pull
request's bar: on the left `#N branch→base · review · head…base` and what
this checkout holds, `● uncommitted`, `N unpushed`, `N to submit` and
`N proposed`, the agent's new comments waiting for you to take or drop;
on the right, after `github`, `N awaiting you` for threads on GitHub, the checks, `mergeable` or
`conflicts`, and the age of the last poll. Each count hides at zero.
`!` is refused with `read-only: @ drafts a comment`; `?` asks the agent
as anywhere else. Bare `:pr` picks another. `:mode tree` returns to the working tree.

While a pull request is open the session polls GitHub about every ten
seconds. It asks for the pull request, its review comments, conversation,
reviews and commits with the ETag of the previous answer, so an unchanged
answer costs no rate limit, and asks GraphQL for the review threads,
force-pushes and checks. When the head or the base branch moves, or the
pull request is retargeted, the session fetches them again and re-lists
the files. The bar shows `↻ 4s`, the age of the last
successful poll. A failing poll turns it to `⚠ stale 2m` with the reason.
Each list reads every page.

`:base` in a pull request picks any point of its history to review the
head against. The picker, titled `review head <sha> against`, lists the
pull request's base, each of its commits as `commit i/n · subject`, each
head a force-push replaced, and `my last review · <event>` at the commit
your newest review was made on, oldest first with `← current` on the row
in use. `⏎` reviews the head against the row, so picking your last review
shows only what changed since. Verdicts are content-keyed, so the ones you
gave earlier stay. A replaced head is fetched by sha into
`refs/remax/pull/N/pushed/<sha>` when you pick it, which keeps it after
GitHub lets it go; the row says when GitHub no longer has it, and
comments on its lines will post as PR-level comments. A tour stays with
the pull request: a range that drops its stops walks pending hunks and
says so.

`:pr edit` switches to feedback mode, for addressing the comments on your
own pull request. Edit mode works only on the pull request's branch: on
it, or at a stop of a rebase that is rewriting it. On the branch it
checks nothing out, so your changes stay as they are. Anywhere else it
leaves this checkout alone, its branch, uncommitted edits and rebase
included, and edits the pull request in a git worktree of its own. The
first time it asks where, in a picker: each worktree of the repository
that already has the branch checked out or is rebasing it (git checks a
branch out in one worktree at a time, so one of those is the only way to
edit it), the default path, and `type a path…`, a prompt prefilled with
the default. The default is `../<repo>-pr-<N>`, a sibling of the
checkout named after the GitHub repository and the pull request, and the
`pr-worktree` setting changes the template; a relative path resolves
against the checkout's root. A new path is added with `git worktree
add --detach` at the fetched head and checked out with `gh pr checkout
N` inside it, as a job; git's or gh's refusal shows and the session stays
read-only where it was. remax remembers the worktree for the pull
request, so later `:pr edit`s go straight to it, also after a restart;
one that has been removed is forgotten and the picker opens again, and
one that has wandered onto another branch, or was left detached by a
failed checkout, is checked out again first. remax never removes a
worktree; `git worktree remove` does.

The session then moves into the worktree as `:repo` would, remembering
its place in the checkout it left, and the header names the worktree.
The worktree is a repository of its own to the store: verdicts, notes
and drafts made there are keyed by its path, and `remax list` there
lists them. `:pr review` returns to the checkout it came from, read-only
on the pull request at the file and hunk it left; `:mode tree` returns
there in its working-tree mode; `:pr M` and a row of the `:pr` picker
return there first and open the other pull request. `:ref`, `:commit`
and `:mode head`, `unstaged` and `untracked` act inside the worktree,
and `:repo` lists it beside the checkout for the rest of the session.
The worktree keeps its edits. Nothing is pushed or posted to GitHub on
the way in or out. In edit mode the session reviews the working tree
against the
merge-base of `HEAD` and the base branch's fetched tip, worked out again
on every refresh, so rebasing the branch onto a newer base adds none of
the base's changes to the diff, and the `N unpushed` count holds only
commits on neither the fetched head nor the base. When a refresh finds
the tree has left the branch, after `:checkout` or a checkout from a
shell, the session drops back to read-only and says so. At a stop of
the branch's own rebase it shows the stopped commit alone, as the
working tree does at a stop: the git bar keeps the pull request's bar
with `⟳ stop k/n`, the unpushed count is hidden until the rebase ends,
and `:continue` folds the edits into the stopped commit as it does in
any rebase. Open each pull request of a stack in turn this way to
address its feedback in the commit it belongs to. The git bar's chip
reads `edit`. The files are editable, and `!` and `?` mean what they do
anywhere else. A tour stays with the pull request across both modes.
`:pr review` returns to the read-only head as fetched.

### GitHub threads in the body

A review thread on a line opens under it as a log, in review and edit
mode alike. The header reads `↪ thread · <state> · N on GitHub · N draft
· N proposal · N local`, where the state is `awaiting you`, `awaiting
them`, `awaiting the author`, `your reply is pending` or `resolved`. On
someone else's pull request, a thread you have not posted in awaits the
author rather than you. Each post is a row: the
author right-aligned in a column, a rail, the body rendered as Markdown
(headings, bold, code, links, lists and tables; links and images open
on click in a terminal that supports OSC 8; a `<details>` block shows
its summary as `▸ <summary> · za opens`, and `za` with the band on the
post opens and folds it), and its age at the end of
the first line. Your pending reply has a `┆` rail and `draft` in the
age slot, an agent's proposal `✦ claude` and `proposes`, and local
talk with the agent `⇄ you` with a `╎` rail and `local`. `za` folds
and opens any thread on GitHub. A resolved one starts folded, as `✓
resolved · <author> · <first line> · za opens`, and an open one starts
open and folds to `▸ <state> · <author> · <first line> · za opens`. The gutter marks a thread's line `↪` and a
draft's line `@`.

`j` from a line with a thread enters it, and `j`/`k` then move by post
through the posts bound for GitHub (posted, draft, pending reply,
proposal), skipping local ones; past the last post the cursor moves on
down the file, and `k` from the first returns to the line. `j` and `k`
visit posts in the order they are drawn, so `k` from the line below a
thread climbs into its last post, and a thread on removed lines, drawn
above the line they rest before, comes between that line and the one
above it. The
selected post wears a strip of its keys and the status line names it.
On another reviewer's post: `r` replies, `?` asks the agent about the
thread and `!` flags it for the agent (outside read-only review), marking
the thread's lines `?` or `!` when you save, `+` opens a picker of GitHub's eight reactions (one of yours
again removes it), `y` copies the post's link and `Space u` resolves the
thread on GitHub at once, or unresolves a resolved one. Accepting its
lines leaves the thread open on GitHub and clears your talk with the agent
on it. On your own
posted comment `e` reopens it and saving edits it on GitHub at once. On your pending text: `e` reopens
it in the popup it was written in and `dd` discards it, asking first
when text was typed. On an agent's proposal: `⏎` takes it as your own
reply, opening it in the reply popup, and `dd` drops it. Dropping the
last unsent post of a new comment thread drops your talk with the agent
on it too, asking first. Of the local
posts, only your own notes take the band: `e` on one opens the note box
right under it with its text, and saving rewrites the note where it
stands. The agent's local posts are read, never selected. In the emacs keymap the same verbs sit under
`C-c`: `C-c r`, `C-c ?`, `C-c !`, `C-c g`, `C-c e`, `C-c d`, `C-c +`, `C-c y`,
`C-c u`, `C-c C-c` takes a proposal, `C-c z` folds, and `C-n` enters
the thread.

`r` from a code line with a thread replies to that thread, in a box
drawn under the thread the way a note's reply is (see [Notes to the
agent](#notes-to-the-agent)); when the line holds several threads,
`Tab`/`S-Tab` in normal mode (`M-n`/`M-p` in emacs) pick one, oldest
first. A floating popup lists them under `goes to` instead.
`?` asks the agent about the thread; on a line with none, `?` questions
the lines as anywhere else. `@` comments on the selection or the cursor's line as
a new thread, and `C-s` in its popup inserts a ````suggestion```` fence
with the commented lines as the head has them. A box in the body has the thread's log right above it already. A floating popup shows where it is, the thread's log above the editor
(its first post and newest two in full, the rest collapsed to one line
each; `za` in normal mode, or `C-c z` in emacs, unfolds them all; it
opens at its newest post, and `↑`, or `k` in normal mode, from the text's
first line scrolls up through it, `↓` or `j` back down), a rule naming what the text becomes, and its keys: `⏎` in normal mode queues the text for `:submit` or saves it, `C-g` opens a
picker of the pull request's commits and inserts the chosen sha, `C-c`
(`C-c C-k` in emacs) discards, and in the reply popup `?` or `!` turns the text into a question
or a flag for the agent while `r` turns it back. Replies,
comments and taken proposals wait for `:submit`; nothing reaches
GitHub until then.

### Notes to the agent

A `!` or `?` note with no GitHub thread, in a pull request or an
ordinary review, draws under its last line as a plain log: the author,
a `╎` rail, the body and the age, with no header. The cursor never
enters it; on a noted line the status line reads `? reply to the agent
· ⏎ accept`, and accepting the lines retires the note. Notes ending on
one line stack oldest first, each after the first labelled with its
range, such as `╶ 78–80`.

The note you write opens in a box in the body, in insert mode, at the
place it will draw once saved, so a reply is typed under the
conversation it answers. When the selection touches one note, the box
opens as the reply to it, under that note's log; otherwise it opens as
a *new note* under the selection's last line. For each note the
selection touches there is a reply that leaves the note's lines alone
and, when the selection reaches past the note's lines, a join that adds
the post and grows the note to cover the selection; a join's box sits
under the line the grown note will end on. The box's top border names
where the text goes and, after `→`, the other places it could go.
`Tab` and `S-Tab` in normal mode (`M-n`/`M-p` in emacs) move the box
between them in the order they sit down the file, wrapping at the end,
and the view scrolls to follow. To ask the agent about a
GitHub thread, use `?` on its highlighted row instead. The box
discards with `C-c` (`C-c C-k` in emacs), or `Esc` in normal mode. The
popup floats instead when the inbox is open or the line the text would
draw under is not in the file on screen. Notes written by earlier
versions of remax are read in place and take replies like any other.

A note stays on its lines while its first and last lines survive in
order; a note grown by a join counts all its lines. Otherwise it is
outdated, and it draws once, after the line the diff from its commit
maps its old lines to, as `╭ outdated · was 765–794, which left the
file`, then its old lines with their old numbers (the first three, then
`⋯ N more lines`), then its log. On that line the status line reads
`960 · 1 outdated note   ? reply to the agent · ⏎ accept retires it with
the hunk`; `?` there lists `reply to the outdated note` under `goes to`,
and accepting that hunk retires it. A GitHub thread GitHub marks
outdated draws the same way, quoting the lines GitHub kept. Notes from
earlier versions have no commit and never go outdated; when their lines
are gone they do not draw.

### The PR view

Opening a pull request lands on its own page, in place of the body. `Esc` and `Space o` (`C-c o` in emacs) go to the diff, and `Space o` returns. A change of review mode or base also goes to the diff, and so does every move to a place in it: a file or hunk picked in the file finder (`Ctrl-p`, `Space f`), the project tree or the open files, a project search hit, a hunk from `Space m`, `'`, `)` and `(`, `/` with `n` and `N`, `ga` and the other `g` moves, `:open`, `:N`, `:tour N` and `Space e` all land there as they do from the body. It opens with the title, a line of facts (author, commits,
force-pushes, reviewers, labels, `draft`), the description rendered as
Markdown with its reactions, `checks  ✓ N passed · mergeable` (`c`, or `C-c k`, lists the
checks), then the conversation on one gutter: each PR-level comment and
review as a `●` entry with its author, age and event, each review
thread nested under the review that started it with `path:range ·
state`, its diff lines as a highlighted code block with their signs and
line numbers, taken from GitHub so they read the same whatever is
checked out, and its log as the body draws
it. `za` folds a thread to one line and opens it again; resolved
threads start folded. Commits join the timeline at their commit dates: consecutive commits by one author sit under `● author · age · added N commits`, one row each with the short SHA and subject, and `…` after a subject marks a message folded away. A force-push reads `● author · age · force-pushed old → new`. Your drafts
on the pull request follow the posted entries as `◌ you · draft · sends
with :submit`, then `◌ you · pending review` holds your line comments
and the agent's proposed ones as threads, like a posted review. Pending
replies sit inside their threads, and the last line
counts `drafts · N to send · :submit sends`.

`j`/`k` move by the description, post and commit, including posts inside threads, and the selected
post wears its key strip. On the description, `+` reacts and the title stays on screen. On a post, `r` replies (on a PR-level comment or a
review summary, a quote-reply as a new PR-level comment), `?` asks, `+`
reacts (not on a review summary, which GitHub gives no reactions), `y`
copies the link, `Space u` resolves or unresolves a thread, `e` and `dd` act on your pending text, and
`⏎` takes a proposal or, on a thread's posted comment, opens its lines
in the diff, or the nearest line when they have left the file. `]` and `[` jump to the newest post of the next or previous thread awaiting you, wrapping around the timeline (`C-c ]` and `C-c [` in Emacs keys), and a proposed comment counts as awaiting you. Your pending comments and the agent's proposed ones follow the timeline. `@` drafts a PR-level comment. On a commit, `za` (`C-c z` in Emacs keys) shows or hides its message, and `⏎` opens the commit in the diff as `:pr commits` would.

### Recent feedback

`Space i` (`C-c i` in emacs, or `:feedback`) opens every conversation
in one popup, newest activity first: GitHub review threads, PR-level
comments, reviews that say something, and your `!` and `?` notes to the
agent, in a pull request or any other review. Each row reads `glyph ·
place · author · age · first line` of its newest post; a thread awaiting
you stands out, a resolved one is dimmed, and one holding your draft or
an agent's proposal sorts to the top. The right side shows the lines the
conversation was made on, from GitHub's hunk for a thread or the noted
lines for a note, and its log below them.

`j`/`k` move (`C-n`/`C-p` in emacs), `g`/`G` go to the ends, `C-d`/`C-u`
scroll the right side, and `/` filters on place, author and text, `⏎`
keeping the filter and `Esc` clearing it. `⏎` on a row goes to the
conversation: the file opens on its line with the thread's newest post
selected, and the hunk holding it becomes the current one. When its
lines have left the file it lands on the nearest line and says `that
hunk is gone · nearest line N`. A PR-level comment or review opens the
PR view on it. `r` writes a reply on the right side, under the
conversation's log. On a GitHub conversation it replies to the newest
posted comment, queued for `:submit` like any reply; on a note it is
your next word to the agent, saved at once, and the note's marks stay as
they are; `?` or `!` in the reply's normal mode marks the lines again as
it saves. The list stays open beside it. `Esc` closes it (`C-c C-k` in emacs).

### Submitting

`:submit` opens `submit review · #N` over the code: the event (`h`/`l`
pick Comment, Approve or Request changes; on your own pull request,
and in feedback mode, the review is a Comment and the event row is
hidden), the summary, which opens in insert mode, and `going out · N`
listing every pending comment and reply with its first line: `@
path:line new comment`, `↪ path:line reply to <author>`, `@ PR-level
comment`. `Tab` enters the list, where `j`/`k` pick, `e` opens the
item's popup and returns to the dialog when it closes, `dd` drops it and
`⏎` jumps to its line. `⏎` on the summary sends one review on the pull
request's head with the summary and every new comment whose lines the
head's diff still holds as an inline comment, then each reply under its
thread, then each PR-level comment, and a new comment off the diff as a
PR-level comment naming its file and line. Each item leaves the store
the moment GitHub accepts it, so a session that dies mid-send does not
send it again. The dialog closes as the send starts and the header
shows `✧ submitting the review` until it lands, so you keep reviewing
meanwhile; `:submit` waits until it does. A refusal brings the dialog
back with your summary, the rest of the items and GitHub's reason, and
`⏎` sends them again. `:submit` is refused on a
merged or closed pull request.

`:pr commits` walks the pull request one commit at a time, each reviewed
read-only against its parent. The git bar shows `commit 3/7`, and `]` past
the last hunk of a commit moves to the next one, `[` before the first to
the previous. `:base` returns to a range. The walk is read-only, so from
edit mode `:pr review` first. `:pr edit` on commit k edits
that commit: it brings the session to the pull request's edit checkout,
the worktree or this checkout when it is on the branch, refuses tracked
changes there as `:rebase` does, and starts `git rebase -i` from k's
parent with k marked `edit`, so the session lands at a stop showing k
alone and `:continue` folds the edits into k and replays the rest.
While that rebase is stopped at k, `:pr edit` on a later commit marks
it `edit` in the running rebase too, says so, and stays at k, so a
later `:continue` stops there as well; on k itself it enters the stop;
on an earlier commit it refuses, because git cannot rewind a running
rebase: `:continue` to the end or `:abort!` first.

## Working with agents

The review loop closes with coding agents. An agent's edits stream into
your open session live (files reload, touched lines return to pending);
your feedback flows back through the store:

1. Mark a line or hunk `!` (fix this) or `?` (explain or fix), and give
   the reason in the note popup that opens.
2. The agent runs `remax -C /path/to/repo list --awaiting agent` and
   gets each conversation's id, file, verdicts, exact line text,
   position, and your note, trimmed to the first lines and the last two
   posts; `remax show ID` prints one whole. Feedback given
   during a `:rebase` stop also carries the commit it is about
   (sha + subject — final values, since stops only rewrite forward), so
   an agent can land fixes in the introducing commits; ambient feedback
   carries no commit and agents recover one from the line text with
   `git blame` when it matters.
3. For a `?` it can answer in place: `remax reply ID "text"` (the id
   comes from the listing: a note's own, or a GitHub thread's, or any
   prefix of it no other conversation shares) posts into
   the conversation, rendering live in order under your note with the
   agent's name. On a GitHub thread the post stays local to the two of
   you. `remax comment HUNK TEXT` proposes a new GitHub comment on a hunk
   and `remax comment --revise ID TEXT` proposes text for a
   conversation; you take either with `⏎`, and only then does it wait
   for `:submit`. Until you take it, `remax comment --withdraw ID` lets
   the agent drop its proposal, and a proposed comment's local talk goes
   with it. Each command says where its post landed: `repo-wide`
   for a note, `on PR #N` for anything bound for GitHub. When a pull
   request is closed and reopened under a new number,
   `remax move ID --pr N` files a draft and every post on it under the
   new one.
   The thread is ordered and two-way: `?` on the noted line answers
   their post, and it appends as your follow-up. **Accepting the lines resolves the
   whole conversation** — the thread clears when you mark them
   reviewed, so "read the answer, `X Enter`" is the one-gesture close.
   `Space u` dismisses a conversation without accepting anything.
   An agent can also open a note of its own with
   `remax note PATH:FIRST-LAST "text"`, on changed lines of the view you
   last had open. It draws like a reply, waits for you until you answer
   or resolve it, and never reaches GitHub.
4. It fixes the code; the fixed lines automatically come back as pending
   in your session; you accept or push back.

When `:pr edit` moves the session into a pull request's worktree, or
any command moves it back, the agent has to know: it edits files and
reads feedback at the path it was pointed at, and the worktree's work
is keyed under the worktree's path. The move is recorded as the group's
latest, a checkout and its pull request worktrees being one group, and
`remax list` on any path in the group reports it, as a `moved  PR #N
review is in …` line and a `review_moves` entry in `--json`; it wakes a
watch as a flag does, and each move replaces the last. An agent
whose `-C` does not already cover the path follows it, as the guide
says. Switching among the group's checkouts with `:repo` or `:open`
records a move too; quitting records none.

`remax guide` teaches an agent this protocol, a page at a time:
`remax guide index` gives the overview and links to the rest, which
live in `guide/` and are built into the binary.
`skills/remax-review/SKILL.md` points Claude Code at it;
`remax setup --yes` links the skill into Claude's config (see [Setup](#setup)).
Anything already there under the same name is moved to
`~/.claude/remax-backup/` and put back by `remax setup --remove`. To use
it in only one workspace, symlink it into that workspace's
`.claude/skills/` instead.

### A guided tour

An agent can present a change rather than wait to be asked about it.
Ask from inside the session with `:tour ask schema changes first`, or
in the agent's own terminal — "give me a tour of the commit I have
open" — and it builds one out of the change set as your session sees
it:

```sh
remax -C /path/to/repo hunks --json        # the hunks, one id each
remax -C /path/to/repo tour begin --name "the new table"   # empty the old tour, name the new one
remax -C /path/to/repo tour step ID "Start here: the new table"
remax -C /path/to/repo tour step ID,ID "The two call sites it changed"
```

With no ref flags the commands follow the view your session last had
up, so a tour of `:ref feature` or `:commit abc123` lands on the
right hunks without the agent being told; `--ref REF [--base BASE]` and
`--base REF` name a view outright, and any spelling of the same commit
reaches the same session, a branch name or a sha alike. A pull request
is a subject of its own: the tour of `--pr 482` stays with that pull
request when its head moves or its base changes, and `--pr N` names it
when no session has it open. The moment the first step lands your
session switches to `:walk tour`: `]`/`[` follow the steps in order,
the header counts `tour 2/5`, a bar under the header names the stop
you are on, and every hunk in a stop carries a header above it on its
own background — `stop 2/5` plus the stop's title when the agent gave
one — with the stop's note under the header on its first hunk. Notes are narration, not feedback: they never count as
outstanding and nothing waits on them.
Space p or `:walk pending` leaves the tour; a file switch, a grep hit
or Space a can wander off it too. `:tour` brings you back to the last
stop you were on, and `:tour 4` jumps to stop four. `Space T` (`C-c T`
in emacs, or `:tour list`) lays the whole tour out in a popup, every
stop with its note and files, and `⏎` takes you to the one selected. A tour belongs to the view it was built for; switching the
subject puts it away and `tour begin` on the same view replaces it.

An agent can bring you critical code early, too: `remax snapshot NAME`
keeps the working tree as it is under `refs/remax/snapshot/`, without
touching the working tree, index or branch, so a tour of a few hunks
holds still while the agent keeps working and your notes reach it as
you write them.

An agent can also prepare a tour for later. It names the view with ref
flags and the tour with `--name`, and `:tours` lists every tour kept for
the repository by name, view and age. `⏎` opens the tour's view and
starts it at the first stop. `Space T` opens the same list when the
view you have open has no tour, and `remax tour list` prints it.

### Rating hunks by importance

For a long review, ask the agent to rate every hunk: `remax importance
LEVEL ID[,ID...]` marks hunks `low`, `middle`, `high` or `critical`,
using the ids `remax hunks` prints, and `hunks --json` reports each
hunk's rating back. The session picks the ratings up as they land. The
tray shows a bar per rated hunk, the header names the current hunk's
level, and `Space I` or `:importance` filters by it, as *The screen*
describes. A rating is keyed by line content like a verdict, so an
edited line loses it. `remax guide importance` is the agent's side.

### Pointing the reviewer

An agent can move your session with `remax do`, which runs a `:` command
in the remax open on the same checkout, in the same komux tab:

```sh
remax -C /path/to/repo do :go 3915dc41      # this hunk
remax -C /path/to/repo do :go src/Git.hs:40 # this line
remax -C /path/to/repo do :highlight src/Git.hs:40-52 # these lines, lit up
remax -C /path/to/repo do :tour 3           # this stop of the tour
```

Only commands that look, move or change what you are reviewing run this
way: `:go`, a line number, `:open`, `:grep`, `:tour N`, `:base`, `:pr N`,
`:repo` and the like. `:submit`, `:revert`, `:abort!`, `:set`, `:q` and
everything else that changes something are yours alone, and `remax do`
says so. Whatever the agent ran shows on a line under the header,
`↪ Claude ran :go 3915dc41`, until you move away from where it left you.
A `:go` or `:highlight` from an agent also turns `:follow` off, so the
next edit does not take you somewhere else.

A command that arrives while you are typing, or have a popup open, waits.
When you are free remax asks `Claude asks to run :go 3915dc41 · y runs ·
any other key drops`, and nothing runs until you answer. A newer command
replaces one still waiting.

The session listens on a socket in `$KOMUX_TAB_DIR/remax`, or in
`$XDG_RUNTIME_DIR/remax` outside komux, so an agent in one tab never
moves a review open in another.

## Configuration

`~/.config/remax/config.toml` — flat `key = value` lines, `#` comments,
every key optional (defaults shown):

```toml
keys = helix          # helix | vi | emacs
scrolloff = 5         # rows kept visible around the cursor
note-on-flag = 1      # ! and ? open the note popup immediately
ignore-whitespace = 0 # 1 ignores all whitespace changes; indent ignores only indentation
ignore-generated = 1  # 0 reviews files .gitattributes marks linguist-generated
settle = 1            # accepted lines glow green for a moment as they clear
tray = 1              # the tray starts open; Tab still toggles it
split-threshold = 20  # hunks at or under this never split
piece-min = 6         # smaller pieces merge forward (within a function)
piece-max = 32        # bigger pieces keep splitting
pr-worktree = ../<repo>-pr-<N>  # where :pr edit puts a pull request's worktree
theme = harbor        # harbor | helix | the name of any helix theme
archive-notes = 0     # 1 keeps retired notes in the store's archive (see Retired notes)
```

`theme = harbor` (default) draws in Harbor, the theme vendored into
remax. `theme = helix` follows the `theme` in
`~/.config/helix/config.toml`, and falls back to Harbor when helix names
none. Any other value names a theme, looked up as
`~/.config/remax/themes/<name>.toml` first, then in the helix theme
directories, then among the themes built into remax (`harbor`,
`jellybeans`); a name found nowhere falls back to Harbor. Themes there
are helix themes, and `inherits` works across all of those places, so a
file in `~/.config/remax/themes` can start from `inherits = "harbor"`
and change a few colours. Besides the usual helix scopes remax reads
`diff.plus.line` and `diff.minus.line` for the wash behind an added or
removed line, and `diff.plus.word` and `diff.minus.word` for the changed
words inside one; a theme without them gets washes blended from its
`diff.plus` and `diff.minus` colours.

`pr-worktree` is a path template: `<repo>` is the GitHub repository's
name and `<N>` the pull request number, and a relative path resolves
against the checkout's root.

`keys = helix` (default), `keys = vi`, or `keys = emacs` picks the
keybinding family.
Every setting can also be changed live from inside the session:
`:set` lists current values, `:set KEY` shows one, and `:set KEY VALUE`
applies immediately (split knobs re-split on the spot) and persists to
the config file. Unknown keys and unparsable lines are ignored. A `.remaxignore` at the
repository root (one pattern per line, `#` comments) keeps files out of
the change set entirely: a path prefix matched by component (`gen`
covers `gen/a.txt`, not `generated.hs`) or a `*suffix` form
(`*.min.js`). Check it in — generated trees are a team-wide fact.
Ignored files can still be `:open`ed. Files that `.gitattributes` marks
`linguist-generated`, the ones GitHub collapses in a pull request, are
left out the same way, and the header says how many, such as
`12 generated files left out`. The attributes come from the commit under
review when reviewing a ref or a pull request, and from the working tree
otherwise. `Space G` (or `:set ignore-generated 0`) brings them back
without a restart, for when a regenerated client needs checking against
its spec; `remax hunks` follows the same setting, so an agent sees what
the reviewer sees. A file git does not track yet is
part of the review as soon as it is written, reviewed as a pure addition
— `:set untracked 0` leaves them out for a repository full of stray
files. `:open` of a path belonging to another checkout this session knows
about switches there and opens it, so its verdicts are recorded against
the repository that owns it. The header's pending
count reads `N pending here · M overall` — per current file, and across
the whole change set.

## How review state works

Each changed line is keyed by content — repository, file, the line text
with its `+`/`-` marker, and a copy ordinal for identical twins — under
the `remax/1` scheme.
Keys carry no positions, so verdicts survive line shifts, rebases, and
hunk-boundary changes. A hunk is pending while any of its lines lacks a
verdict; add one line to a reviewed hunk and it comes back with the old
lines dimmed.

Verdicts live in `~/.local/state/remax/review.db` (sqlite): `line_verdict`
rows (key, file, line text, verdict, pass) plus a `pass` table recording
when each review ran and what scope it covered.

### Retired notes

With `archive-notes = 1` in the config, a note that ends is kept; with the
default `0` it is deleted, and `remax notes --json` lists only the open
notes plus whatever the archive already holds.

A note ends when the review moves on: its lines are accepted, `:resolve`
or `:resolve all` closes it, or it was outdated and the hunk it hung
under is accepted. With archiving on it is *retired*, not deleted: the note and every
post in it, the reviewer's and the agent's, move to archive tables in the
store with a retirement time, and nothing that reads notes (the punch
list, `remax list`, `remax watch`, the session) sees it any more. The note
keeps its repository, file, side, the text and number of each line it
covered, and the commit and ref those lines were last reviewed at, so it
still says what it was about once the verdicts on those lines are gone.
`remax forget` archives notes the same way, only those under the path it was given. Discarding a note popup that
was never saved, and the agent's talk on GitHub threads, are still
deleted outright.

`remax notes --json` prints every note in the store, whatever the
current directory, as a JSON array, in the order the notes were started, those without posts
last; `--retired` keeps only
the retired ones:

```json
[{"id": "…", "repo": "/path/to/checkout", "state": "retired",
  "retired_at": "2026-11-20T16:12:51Z", "file": "src/a.hs", "side": "head",
  "verdict": "flagged", "ref": "feature", "commit": "abc123",
  "lines": [{"line_no": 12, "text": "+  foo bar"}],
  "posts": [{"kind": "aside", "author": "viewer", "body": "why?",
             "at": "2026-11-20T16:10:02Z"},
            {"kind": "aside", "author": "agent:claude", "body": "because…",
             "at": "2026-11-20T16:11:30Z"}]}]
```

`state` is `open` or `retired` (`retired_at` is null while open);
`ref`, `commit`, `verdict` and `side` are null where unknown, as they are
for notes from before the store kept them. Times are UTC.

### Where a conversation lives

Every post lands where its conversation lives, whoever writes it and
whatever view they are in:

- **Notes** (`!`, `?`, and an agent's reply to a verdict with no note
  yet) are repo-wide, like verdicts. They draw in every view that holds
  their lines, and as outdated where the lines are gone.
- **GitHub threads, PR-level comments and reviews** live on their pull
  request. `:mode tree` keeps the last pull request's threads on screen,
  and a reply or a `?` written there still goes to that pull request.
- **Drafts** (`@`, a PR-level comment, `remax comment HUNK`) belong to
  the pull request they were written for: the one open, or the one last
  open in the session. A draft written with no pull request in view
  belongs to none and shows in every pull request until it is submitted
  or an agent moves it with `remax move ID --pr N`.

A view loads the repo-wide notes and the work of its pull request: the
one it reviews, or after `:mode tree` and friends, the one last open.
`remax show ID` says where a conversation lives: `repo-wide` for a note
or a draft that belongs to no pull request, else `on PR #N`.

## Filesystem awareness

A watcher on the repository keeps the screen honest while you work
elsewhere (helix, git, a build):

- a watched file changed on disk → reloaded in place, decorations rebuilt
  (if you're mid-insert, your edit wins on Esc and a warning shows)
- `.git` index/HEAD/refs changed → the change set is re-listed: new files
  appear, vanished ones drop out, changed bases re-diff (throttled to
  twice a second; `dist-newstyle`/`.stack-work`/`node_modules` ignored)

## Performance

Startup watches only the directories holding changed files plus `.git`
(never a recursive walk over build artifacts), and syntax highlighting is
computed lazily — a file gets its real colors the moment it is first
shown, never sooner. Decorations are cached per file and rebuilt only on
text change; while typing, only the edited line is re-tokenized.
Rendering materializes only ±300 rows around the cursor. The diff runs
under a 400ms budget (a heavily rewritten file degrades to one
whole-file hunk instead of hanging), tokenization under 800ms (degrades
to plain text), and files over 10k lines render plain outright — they
are almost always generated. The text buffer is a purpose-built line
zipper (Remax.Zipper): the off-the-shelf one constructed its state
character by character, quadratic in line count. Measured: ~50ms to first frame on a small
change set; ~1.5s on a 35-file set with several 4k-line files inside a
20k-directory repo.

One trade from selective watching: a file in a directory containing no
changed files won't fire a watcher event when edited; its entry into the
change set is noticed at the next git-state event instead.

## Highlighting

Tree-sitter, fully self-contained: the MIT runtime and fifteen grammars
are compiled into the binary (haskell, purescript, python, yaml, json,
toml, hcl/terraform, sql, bash, nu, markdown, typescript, tsx,
javascript, c-sharp — all MIT except hcl's Apache-2.0), with helix's highlight queries embedded (MPL-2.0,
file-level; see vendor/grammars/QUERY-LICENSE.md). Query predicates
(#eq?, #any-of?, and #match? in its anchored-alternation form) are
evaluated; painting follows the innermost-node-wins rule. Markdown
covers block structure (headings, lists, quotes, fences); inline
emphasis and links live in a separate injection grammar not yet wired. No system
tree-sitter, no helix installation, and **no GPL anywhere in the
dependency tree**. Languages without a vendored grammar render plain —
vendoring another is copying its sources under vendor/grammars and adding
one table entry.

## Development

The repo follows the flipstone house layout: `./scripts/bootstrap` once
(creates the shared stack volume and `.env`), then `./scripts/test`
builds in the `haskell-tools` dev container (`compose.yaml`), and
`./scripts/build` formats with fourmolu first. `package.yaml` is the
source of truth — `remax.cabal` is hpack-generated. Plain `cabal build`
also works outside the container.

### Documents

`docs/watching-mechanism.html` draws how the watching/working mark in the
header is arrived at: what the agent's two processes write, what the
session polls, why the heartbeat is a directory of files rather than a
row in the store, and what each way of losing an agent looks like from
the reviewer's side. Open it in a browser; it is self-contained.

### The hero recording

`scripts/hero-cast` regenerates `hero.gif` with no human at a terminal:
it builds the standard state with `scripts/hero
--no-launch` (a scratch repo at `/tmp/remax-hero` mid-rebase, stopped on
its first commit, seeded with accepted files, a flagged hunk and a
questioned hunk with notes, and the current file's hunks left pending —
store and config sandboxed under the scratch directory), then drives a
short review through a pty and records the emulated screen.

The recording is scripted in `tour` in `scripts/lib/hero_cast.py`. It
starts a komux session from the komux checkout beside this one
(`PTYPARTY_DIR` points elsewhere) with two panes: native Claude on the
left, started with `/remax-review watch` and reacting on its own from
there, and remax on the right — `remax` from the PATH, or `REMAX_BIN`.
Frames are drawn cell by cell with Pillow rather than screenshotted, so
it needs `python3`, `fish` and a monospace TTF and no browser; pyte and
Pillow install into a scratch venv on first run.

That Claude session gets a throwaway `CLAUDE_CONFIG_DIR`
(`scripts/lib/hero_sandbox.py`) with the first-run wizard, the trust
prompt and the permissions already settled, komux's hooks installed, and
the skill installed where it will look for it — an allowlist rather than
`--dangerously-skip-permissions`, whose warning screen would otherwise be
the first thing on camera. Credentials are symlinked, never copied into a
scratch directory. Nothing is recorded until Claude is ready, so settings
your organization manages for the whole machine, such as an approval
prompt or hook output at startup, stay off camera. It costs real model
calls, so regenerating is not free, and no two takes are alike.

Waiting on a model is most of the elapsed time and none of the interest,
so those stretches are recorded as a time-lapse: sampled rarely and
played back fast. Without it a spinner defeats the frame collapsing
entirely and six minutes of wall time becomes six minutes of GIF.

Two things the tour depends on, if you rewrite it. The flagged line is
one that was purely added, since flagging a *changed* line covers both
its removal and its addition and renders the note under each. And the
seeded state leaves exactly one question outstanding: `watch` answers the
punch list before it settles down to wait, so anything seeded is work the
agent must finish before it can react to what happens on camera — and a
flagged line asking for a code change costs minutes of that.

Expect the note to come off its line once the agent fixes it. Verdicts
are keyed by line content, so a rewritten line is a new line and goes
back to pending for the reviewer — which is the design working, and worth
knowing before you wonder where the conversation went.

To eyeball or restage the state by hand, `scripts/hero` builds the same
state and launches remax in it.

## Known v1 edges

- Clipboard reads spawn the helper on each paste, so a wedged `xclip`
  costs a two-second timeout once rather than a hung session.
- Word motions are line-local in the helix keymap; that subset is
  deliberately small ("finer points to be negotiated"). The vi keymap's
  motions do cross lines.
- The code/comment filter classifies textually (comment leaders and
  block-comment tracking), not by tree-sitter: scoped tokens exist only
  for files that have been displayed, and never for the removed side of
  a diff, which is exactly the set the filter has to walk.
- Files without a trailing newline gain one on first write.
- The line being edited shows plain (uncolored) while insert mode is
  active; colors return on Esc when the full tree-sitter pass reruns.
- Binary files are skipped.
