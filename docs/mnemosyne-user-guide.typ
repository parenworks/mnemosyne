#set document(title: "Mnemosyne | User guide", author: "Parenworks")
#let ink = rgb("#152e36")
#let sea = rgb("#006b63")
#let sand = rgb("#f7f2e8")
#let mist = rgb("#ebf4f1")
#let rust = rgb("#9b4224")
#let quiet = rgb("#435f67")
#let mono = "DejaVu Sans Mono"
#let label(s, color: sea) = text(size: 9pt, weight: "bold", fill: color, tracking: 0.85pt, s)
#set page(paper: "a4", margin: (x: 21mm, top: 24mm, bottom: 23mm),
  header: context if counter(page).get().first() > 1 {
    label("MNEMOSYNE") + h(1fr) + label("USER GUIDE    /    0.3.0", color: quiet)
    line(length: 100%, stroke: 0.6pt + sea)
  },
  footer: context {
    line(length: 100%, stroke: 0.5pt + quiet)
    text(size: 9pt, fill: quiet)[Parenworks   /   Development tools #h(1fr) #counter(page).display("01 / 01", both: true)]
  })
#set text(font: "Noto Sans", size: 11.2pt, fill: ink, lang: "en")
#set par(leading: 0.68em, spacing: 0.98em)
#show heading.where(level: 1): it => block(above: 0pt, below: 13pt)[
  #text(font: "Libertinus Serif", size: 30pt, weight: "bold", it.body)
]
#show heading.where(level: 2): it => block(above: 14pt, below: 5pt)[
  #text(size: 13pt, weight: "bold", fill: sea, it.body)
]
#show raw: set text(font: mono, size: 0.88em)
#show raw.where(block: true): it => block(width: 100%, fill: ink, inset: 10pt, radius: 3pt)[
  #set text(fill: white, size: 10.3pt)
  #set raw(theme: none)
  #it
]
#let chapter(n, name) = {
  pagebreak()
  label("CHAPTER " + n + "   /   " + name)
  v(10pt)
}
#let note(title, body, warn: false) = block(width: 100%, inset: 11pt,
  stroke: (left: 2.5pt + if warn { rust } else { sea }),
  fill: if warn { sand } else { mist })[
  #text(weight: "bold", fill: if warn { rust } else { sea })[#title] #body
]
#let pairs(..rows, left: 34mm) = {
  set text(size: 10.6pt)
  table(columns: (left, 1fr), stroke: none, inset: (x: 7pt, y: 6pt),
    fill: (x, y) => if calc.even(y) { mist },
    ..rows.pos().enumerate().map(((i, v)) => if calc.even(i) {
      text(fill: sea, weight: "bold", v)
    } else { v }))
}
#let jump(dest, page-no, title) = link(dest, block(width: 100%)[
  #text(weight: "bold", fill: sea, page-no) #h(11pt) #title
  #h(1fr) #text(fill: quiet)[#sym.arrow.r]
])

#label("PARENWORKS     /     FIELD MANUAL     01")
#v(12mm)
#text(font: "Libertinus Serif", size: 55pt, weight: "bold")[Mnemosyne]
#v(2pt)
#text(size: 18pt, fill: sea)[User guide for the development register]
#v(7mm)
#block(width: 100%, fill: ink, inset: 17pt, radius: 3pt)[
  #set text(fill: white, size: 11pt)
  #label("A WORKING SESSION", color: rgb("#8ddbc9"))
  #v(6pt)
  #grid(columns: (1fr, 1fr, 1fr), gutter: 15pt,
    [*8   Today* \ Pick the next task.],
    [*6   Pull requests* \ Read the discussion.],
    [*4   Journal* \ Leave a handoff.])
]
#v(4mm)
#text(size: 11pt)[Use this guide at the terminal. The page numbers below are links.
Examples use a checkout under `~/SourceCode` and illustrative project names.]
#v(3mm)
#grid(columns: (1fr, 1fr), gutter: 10mm, rows: auto,
  [
    #jump(<start>, "02", "First start and discovery")
    #jump(<keys>, "03", "Keyboard reference")
    #jump(<today>, "04", "Plan a working session")
    #jump(<github>, "05", "GitHub and change history")
    #jump(<git>, "06", "Read a Git comparison")
  ], [
    #jump(<update>, "07", "Fetch and fast-forward")
    #jump(<journal>, "08", "Journal, ADRs and agents")
    #jump(<history>, "09", "Time travel and recovery")
    #jump(<backup>, "10", "Backup destinations and keys")
    #jump(<jobs>, "11", "Automation and troubleshooting")
  ])
#v(1fr)
#label("EDITION   /   DECEMBER 2026")

Mnemosyne 0.3.0 with Git controls at `219c24f` · Linux / SBCL / Kairos

#chapter("01", "ORIENTATION")
= Start with a local checkout <start>

Mnemosyne records what you know about your projects. Git holds the files
and commits; GitHub holds collaboration history. Kairos keeps successive
observations alongside your private tasks, notes and decisions.

== Before you run it
Use Linux, Git, SBCL with Quicklisp loaded by the SBCL init file, and a
sibling `kairos` checkout. Run the following commands from a terminal,
not an editor output pane. All shell examples assume this working directory.

```
cd ~/SourceCode/mnemosyne
bin/mnemo preview
bin/mnemo scan
bin/mnemo
```

#pairs(
  [`preview`], [Print a plain-text snapshot using an in-memory register. This is neither the saved journal nor a backup.],
  [`scan`], [Discover checkouts, save changed observations and print counts and the current Kairos basis. No Git fetch.],
  [`run`], [Open the persistent register, scan locally and show Projects. No argument does the same thing. `make run` is equivalent.],
)

== Find a project
Press `1`, then `/`. Type `sextant` and press Enter. Move to the row
and press Enter to see the full path, branch and commit. Esc closes
details; Esc again clears the filter. The first persistent transaction
records Mnemosyne itself. The journal starts empty.

The source root defaults to the parent of the Mnemosyne checkout.
Discovery checks its immediate repositories and the immediate repositories
under `lisp/` and `x-lisp-implementations/`. It skips hidden directories
and does not recursively discover every submodule or nested worktree.
Canonical paths identify projects. Moving a checkout creates a new identity;
the previous journal remains available.

```
MNEMOSYNE_ROOT="$HOME/work" bin/mnemo scan
NO_COLOR=1 bin/mnemo
```

#note("One writer at a time.", [Press `q` before using CLI jobs, hooks or
scheduled backups. Accepted changes are already saved. Never remove a lock
to force another process into a live register.], warn: true)

#chapter("02", "QUICK REFERENCE")
= Keyboard reference <keys>
Keys are case-sensitive. Commands act on the highlighted row. A task about
a repo is not a project row: select the project on `1` for Git operations.

== Views and movement
#pairs(
  [`1`  `2`], [Projects · Git attention, including branches without upstreams.],
  [`3`  `4`], [Tasks · Journal, including decisions and saved summaries.],
  [`5`  `6`  `7`], [Issues · Pull requests · Synchronisation history.],
  [`8`  `9`  `0`], [Today · What's changed · Architectural decisions.],
  [`D`  `M`], [Dependencies · Backup destinations.],
  [`j` / Down], [Move down one row or scroll down in a detail view.],
  [`k` / Up], [Move up one row or scroll up in a detail view.],
  [`/`  Enter  Esc], [Filter the tab · Toggle details · Close details or clear filter.],
  [`H`  `[`  `]`  `L`], [Jump to history · Earlier basis · Later basis · Return live.],
  [`q`], [Quit from a view. Inside a prompt, use Esc to cancel first.],
)

== Actions
#pairs(
  [`t`  `p`  `s`], [Create task · Set priority on task, issue or PR · Set task state.],
  [`n`  `A`  `y`], [Write note · Record decision · Copy journal body via `wl-copy`.],
  [`d`  `x`], [Add a prerequisite · Resolve a selected dependency on `D`.],
  [`r`  `v`], [Rescan local repositories · Review cached Git differences.],
  [`F`  `U`], [Confirm fetch and review · Confirm the reviewed fast-forward.],
  [`g`  `a`], [Preview GitHub origin · Save that preview as a private note.],
  [`u`  `G`  `h`], [Sync one project · Confirm bulk sync · Refresh a discussion.],
  [`m`  `b`  `B`], [Remember a destination on `M` · Back up there · One-off backup.],
)

== Prompts
Enter accepts a single line, or the displayed default when empty.
Backspace removes the last character. In multiline text, Enter starts a
new line, Ctrl-S saves and Esc discards the draft. Use your terminal's
paste shortcut with bracketed paste enabled. Switching tabs clears search.

#chapter("03", "WORK PLANNING")
= Plan a working session <today>

Start with `8`. Today means outstanding work, not items dated today.
It combines incomplete tasks, open PRs, prioritised open issues, Git
attention and active dependencies. Waiting and blocked rows follow work
you can act on. See `2` for the wider list, including No upstream.

== Turn a review into a private task
+ Press `6`, then `/`, type the repository or PR number and press Enter.
  Check the owner and repository before acting. The same issue number
  can exist in two remotes.
+ Press `h` for the discussion. Use `j` and `k` to read it. Return to
  the row and press `p` to set your own priority.
+ Press `t`. Accept the proposed follow-up title or enter something
  specific, such as “Check the ARM build before accepting the PR”.
  Choose the task priority separately.
+ On `3`, select the task and press `s`. Use `2` for Waiting if you
  need a reply. Use `1` to reopen it or `4` when you finish.

#pairs(
  [Priority `p`], [`0` Critical · `1` High · `2` Normal (default) · `3` Low · `4` Someday. Lower numbers come first.],
  [Task state `s`], [`1` Open · `2` Waiting · `3` Blocked · `4` Done. Tasks are grouped by state, then by priority.],
  [Link behaviour], [An unfinished linked task replaces the GitHub row on Today. Completing it can reveal the still-open PR or issue again.],
)

== Record a dependency in the right direction
Suppose Cloak needs a change in Fluxion. Select *Cloak* on `1`,
press `d`, enter `Fluxion` and describe what is missing. If names collide,
use the exact registered directory. Self-links, duplicate open links and
cycles are rejected.

Press `D` to inspect the link. Open tasks for Cloak now appear blocked
on Today without losing their stored state. Once the prerequisite is met,
select that link and press `x`. Check for other blockers. A task explicitly
marked Blocked stays that way until you change its state with `s`.

#note("Local means local.", [No priority, task state or dependency action
comments on, closes, approves or merges a GitHub item.])

#chapter("04", "REMOTE OBSERVATIONS")
= GitHub and change history <github>

Use a recent GitHub CLI with `gh api --paginate --slurp` support and
GNU `timeout`. Confirm `gh auth status` shows the intended active account.
Mnemosyne does not switch accounts. Use an account with access to the
repositories you want to read.

#pairs(
  [`g` then `a`], [Preview the selected project's GitHub origin and same-named branch. Press `a` in that preview to save a journal copy. Esc dismisses it without saving.],
  [`u`], [Refresh local observations and save a sync of the selected project's recognised GitHub remotes. The result opens on `7`.],
  [`G`], [Confirm with `y` for all registered projects. Esc stops between requests. Completed checks remain recorded.],
  [`h`], [On an issue or PR, download discussion pages. This includes conversation comments and, for PRs, reviews and inline comments.],
)

== Read a change without losing its context
`7` lists attempts, newest first. Enter shows the remote, time, tips
and outcome. `9` compares the last two successful observations for each
checkout and remote. The first success establishes a baseline. Another
successful sync with no changes can clear a row from `9`; older comparisons
remain on `7`. Failure does not replace a good baseline.

Watch for same-branch tip changes, latest releases, new or changed issues
and PRs, comment and review counts, thread counts and mergeability.
These are net differences, not an event stream. An item added and removed
between checks may go unseen. Refresh text separately with `h`.

== Choose the scope from the shell
```
bin/mnemo sync sextant discourse.el
bin/mnemo sync --discussions sextant
bin/mnemo sync --all-states --discussions sextant
```

With no project names, `sync` selects all registered projects. It treats
GitHub `origin` and `upstream` separately, indexes open items and rechecks
previously open items that disappear. `--all-states` backfills older closed
items. `--discussions` fetches text for every item returned. Both can be
expensive in API quota and disk space. Private discussion text becomes part
of the register. Neither sync nor preview fetches Git objects.

#chapter("05", "GIT OPERATIONS")
= Read a Git comparison <git>

Three different comparisons can describe one checkout. Before deciding
whether to update, check which two commits the screen is comparing.

#pairs(
  [Working tree], [Your files and index versus the checked-out commit, `HEAD`. `Modified` or `Edit` means local changes need attention.],
  [Tracking ref], [A local record of a remote branch, such as `origin/main`. It can be stale. `r` rereads it; only `F` asks Git to fetch it.],
  [GitHub], [A saved comparison marked with a star refers to the same local checkout, origin, branch and commit. Check its timestamp. It may differ from the configured Git tracking branch.],
)

== Interpret the direction from your checkout
#pairs(
  [Clean], [No reported edits or difference against the cached upstream. This does not prove GitHub has not changed.],
  [Matched], [The compared tips agree. Uncommitted work can still exist.],
  [Behind 2], [Two upstream-only commits. Fetch and inspect before updating.],
  [Ahead 1], [One local-only commit. Review it in Git; there is no TUI push.],
  [Diverged], [Both sides have unique commits. `+` counts local commits, `-` remote. The TUI cannot reconcile these histories.],
  [No upstream], [Check `git branch -vv` and the intended remote. To track an existing remote branch, run `git branch --set-upstream-to=origin/main` in Git only if it is the correct target.],
  [Tracking ref missing], [The configuration exists but the cached ref is absent. `F` can retrieve an existing remote branch.],
  [Unknown / Failed], [Check the account, network, branch and history depth. A missing remote branch, detached HEAD or unborn branch is not a clean match.],
)

== Inspect without changing anything
Select a project and press `v`. Check the local and upstream IDs, eligibility
message, latest 20 incoming commits, tip-to-tip patch and tracked changes
against HEAD. Untracked files are not in the patch. A tip comparison on
diverged history is not a proposed merge. Each patch is limited to 65,536
characters; inspect the full diff in Git if truncated.

#chapter("06", "GIT OPERATIONS")
= Fetch and fast-forward <update>

Use this procedure for an ordinary behind branch. If your goal is to review
a pull request, use `6` instead. A PR can conflict even when your local
default branch matches GitHub.

== 1   Fetch exactly one tracking branch
On `1`, select the checkout. Press uppercase `F` and verify the remote
and branch in the question. Type `y` and press Enter. The default is no.
Fetching updates the cached tracking ref, not your checked-out files.
Mnemosyne does not request tags, pruning or recursive submodule fetches.
It allows 60 seconds and will not ask for a password in the TUI.

== 2   Review the fetched preview
Use `j` and `k`. Check *both* full IDs, branch names, diffstat and patch.
For example, if `main` tracks `upstream/main`, this reviews that branch,
not necessarily `origin/main`. If the patch is unexpected, press Esc.
Cancelling leaves HEAD alone; it does not undo a completed fetch.

== 3   Confirm the exact revision
Only in the fetched preview, press uppercase `U`. Check the abbreviated
target, project and branch. Type lowercase `ff` and press Enter.
Enter alone cancels. The command rechecks the plan and uses the reviewed
commit ID rather than a moving branch name.

#note("If an update is blocked", [Do not bypass the check. Inspect the
checkout for edits, untracked files, submodule changes, an ongoing Git
operation, an unexpected switch of branch or a moved tip. Resolve the
cause separately, then start over at `F`.], warn: true)

== 4   Verify before moving on
Run these read-only commands in the selected checkout. Run its normal
tests, then press `r` for local state and `u` for a fresh GitHub check.

```
git status -sb
git branch -vv
git log -1 --oneline
git diff --stat HEAD
```

No automatic pull, stash, rebase, force update, push or conflict resolution
is provided. An interrupted fetch may still have updated a ref; use `v`.
A confirmed fast-forward changes real files. Kairos history cannot undo it.

#chapter("07", "DEVELOPMENT MEMORY")
= Journal, ADRs and agents <journal>

== Leave a useful handoff
Select a project or a row linked to it. Press `n`, give the note a short
title, then enter its source: Manual, IRC, chat or another useful label.
Type or paste the body. Ctrl-S saves it to `4`. Esc cancels.

#note("Example: Fluxion ordering review", [
  Reproduced a stale value on a short path joined to a longer path.
  Next: count recomputations and rerun the Cloak web test. Do not treat
  a correct final value as proof that intermediate renders were correct.
])

Find the entry on `4` with `/`. The search includes detail text and ignores
case. `y` copies its body to the Wayland clipboard using `wl-copy`. A
clipboard manager may retain a copy.

== Keep decisions distinct from tasks
Press `A`, enter a title, then the decision, alternatives and rationale.
Save with Ctrl-S. Mnemosyne assigns the next ADR number. Press `0` for
decisions only. New ADRs
are register entries, not automatically generated commits or Org files.
Record a later reversal as a new decision referencing the earlier number.

== Import a reviewed agent summary
```
bin/mnemo capture sextant < reviewed-summary.txt
```
Use a unique registered project name. Any agent or script can provide
plain text. For automation, run `bin/mnemo scan` first, then pass the
absolute checkout path and send one JSON object on standard input:
```
printf '%s\n' '{"summary":"Review the remaining tests."}' |
  MNEMOSYNE_AGENT=reviewer bin/mnemo agent-hook "$HOME/SourceCode/sextant"
```
Only `summary` is saved. Null skips the event. A missing, blank or
non-text summary fails. Both commands label entries `Agent` unless you
provide `MNEMOSYNE_AGENT`. Identical text from the same source in the
same project is ignored. No hook is installed by default. A busy register
has no staging queue; use manual capture later.

#note("Review before saving.", [Automatic capture does not redact text.
Earlier facts can remain readable in history even after a correction.], warn: true)

#chapter("08", "KAIROS")
= Time travel and recovery <history>

== Inspect a past state without changing the present
Press `H`. Enter a transaction basis such as `b15` or a UTC date such as
`2026-12-16`. A basis identifies a committed state in *this* register, not
a Git revision. Dates include the entire UTC day. Pressing Enter at the
default selects the displayed basis in read-only mode.

+ Check for *READ ONLY* and the basis in the header.
+ Open `3` for task states or `7` for the observations known at that time.
  Press `[` to step back or `]` to step forward one transaction.
+ Press `L` to return live, even if you stepped to the most recent basis.

Navigation, filtering and journal copying still work. Git reads, sync,
register changes and backup actions are blocked in history. You are viewing
recorded evidence, not an earlier checkout or a fresh GitHub response.

== Restore an archive into a separate directory
First close the TUI. Set the paths to your actual archive, its matching
key and a *new* directory under an existing parent. This example assumes
an encrypted archive, even if the original live register was plaintext.

```
archive="/mounted/share/Mnemosyne/example.kdb"
key="$HOME/.local/share/mnemosyne/archive.key"
copy="$HOME/mnemosyne-recovery"
MNEMOSYNE_BACKUP_KEY_FILE="$key" bin/mnemo verify "$archive" &&
MNEMOSYNE_BACKUP_KEY_FILE="$key" bin/mnemo restore "$archive" "$copy"
```

Check that verification and restore succeeded and the expected basis was
reported. To inspect the restored register, use the archive key as its
*live* key for this invocation only:

```
MNEMOSYNE_DB="$copy/register.log" MNEMOSYNE_KEY_FILE="$key" bin/mnemo
```

Opening the copy scans present-day Git state. Press `H` and enter the
verified basis to inspect the archived state. Check the project count and any
known tasks or journal entries. Quit and launch normally to go back.

#note("Keep the original intact.", [Never point the writer at a `.kdb`,
restore over a live register or separate the log from its checkpoint.
An archive does not include source trees or encryption keys.], warn: true)

#chapter("09", "DATA SAFETY")
= Backup destinations and keys <backup>

== Identify the live register
The default is `$XDG_DATA_HOME/mnemosyne/register.log`, normally
`~/.local/share/mnemosyne/register.log`. Set `MNEMOSYNE_DB` for a
separate path. The launcher uses private permissions, but a register is
plaintext unless its key was configured at creation.

#pairs(
  [Live key], [`MNEMOSYNE_KEY_FILE` names a file of at least 32 random bytes. Setting it later is not an encryption migration.],
  [Archive key], [`MNEMOSYNE_BACKUP_KEY_FILE` overrides the live key for archives. This can encrypt backups of a plaintext register.],
  [Default lookup], [If neither key nor a custom database is specified, the launcher looks for `archive.key` in its default data directory. It does not create one.],
)

Keep a protected recovery copy of each key away from the backup destination.
For plaintext recovery with no live key, use `MNEMOSYNE_BACKUP_KEY_FILE=""`
to suppress automatic archive-key lookup. Pre-upgrade recovery archives
beside the log use the old register's encryption mode, not a separate
archive key. Preserve them after migration.

== Remember a mounted directory once
On `M` press `m`. Enter a unique short name, an existing absolute
filesystem path, and `nas` or `local`. Use letters, digits, dots, hyphens
or underscores for the name. Use the mounted path, not an SMB URI.
Select the destination and press `b` to create and verify an encrypted
archive. The shell equivalents below assume a configured key:

```
bin/mnemo remember example-backup /mounted/share/Mnemosyne
bin/mnemo remember USB /mounted/disk/Mnemosyne --local
bin/mnemo destinations
bin/mnemo backup-to example-backup
```

`findmnt` identifies the mount, source and filesystem type. A mismatch
blocks the write. Confirm removable media is mounted before registering it.
The verified timestamp advances only after a successful restore check.

== One-off backup
`B` or `bin/mnemo backup /existing/directory` uses the current archive
key, if any. Read the prompt: this path can write plaintext. Check the
mount yourself. Failed writes may leave partial files. Use only verified
archives; no retention policy removes old ones.

#chapter("10", "OPERATIONS")
= Automation and troubleshooting <jobs>

== Optional systemd user jobs
Initialise the register and test your destination manually first. The
example units expect `~/SourceCode/mnemosyne`. Review paths in your
copies. Use `~/.config/mnemosyne/jobs.env` with mode 0600, substituting
absolute paths. Store key *paths*, not key contents.

```
MNEMOSYNE_PROJECTS=sextant discourse.el
MNEMOSYNE_DESTINATION=example-backup
MNEMOSYNE_BACKUP_KEY_FILE=/home/USER/.local/share/mnemosyne/archive.key
```

Include custom database, root or live-key settings if applicable.
Omitting the project list selects all registered projects. The user
manager needs the intended GitHub account. Sync runs every four hours
at 15 minutes past the hour. Backup runs at 19:00 local time. Both catch
up on activation; backup retries every 15 minutes, up to five starts
in two hours.

Install only the pair you want. Example for backup in Bash; replace
`backup` with `sync` to opt into synchronisation separately.

```
mkdir -p ~/.config/systemd/user
cp -n systemd/mnemosyne-backup.{service,timer} ~/.config/systemd/user/
systemctl --user daemon-reload
systemctl --user enable --now mnemosyne-backup.timer
systemctl --user list-timers 'mnemosyne-*'
journalctl --user -u mnemosyne-backup.service -n 20
```

Use `systemctl --user disable --now mnemosyne-backup.timer` to stop
future runs. This does not interrupt a running job.

== If something looks wrong
#pairs(
  [Empty results], [Esc clears a filter. Check `L`, root and database paths. Use `1` rather than Today to see all registered projects.],
  [Busy register], [Exit the TUI or let the active job finish. Retry the missed operation. Check the user journal for scheduled failures.],
  [Missing details], [Use Enter for a full path or branch on a narrow screen. For remote text, refresh `h`; inspect failures on `7`.],
  [Backup refused], [Confirm the mount, directory and matching key. Do not register a fallback local folder under a disconnected share.],
  [Verify a build], [`make unit` runs FiveAM. `make integration` or `make smoke` drives a real terminal with Python 3. `make test` runs both.],
)
