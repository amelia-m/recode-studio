# Provisional decisions, 2026-12-08

**Every decision here is provisional and waits on Amelia's confirmation.**
Amelia, 2026-12-08: "for outstanding items that are questions, if there is a
strong recommendation or an easy revert, log those decisions and dispatch
agents to do a first pass and I'll confirm later".

Each one is taken from the options memo at `_scratch/decisions/memo.md`, which
set out what was at stake, the options with their costs, what comparable
packages do, a recommendation and what the recommendation assumed.
This file records which option was taken and why, so that confirming or
reversing it later is one decision rather than a re-derivation.

Each is implemented on its own branch off `main` at `7e495fc` and is not
merged, so reversing one costs deleting a branch.
Nothing here is pushed.

## D1. Spreadsheet formula escaping: escape at both writers (memo 2, option A)

A cell whose text begins `=`, `+`, `-`, `@`, tab or CR is written verbatim
today, so a spreadsheet evaluates it on open: a cell reading `-2+3` displays as
`1`, and `=HYPERLINK(...)` is a live exfiltration vector in a file the app
tells its user to share.

**Taken:** escape at the cleaned-CSV writer AND in the generated script,
identically, so the bundle's byte-identical reproduction promise holds by
construction rather than being traded away.
`=`, `@`, tab and CR are always escaped; `-` and `+` only when the cell is not
a valid number, so ordinary negative numbers are untouched.
A one-line note in `provenance.txt` says why a cell reads `'=SUM(A1:A2)`.

**Not taken:** escaping in the rule files as well (memo option B), which would
change the rule round trip for a hazard nobody has reported; and a
documentation-only note (option C), which leaves the vector live.

**Assumption the memo flagged:** that an escape character is acceptable in the
cleaned copy at all.
If the cleaned CSV must stay character-identical to the source data, only the
documentation note is available and this decision reverses.

## D2. The literal `<NA>` collision: refuse it, keep the encoding (memo 3, option C)

A rule whose `old_value` or `new_value` is the four-character text `<NA>` is
destroyed by the CSV round trip, because that string is the file's
missing-value sentinel: on read the rule silently switches to targeting
missing cells, or becomes a blanking rule.

**Taken:** a validation class that reports the value and refuses it, leaving
the file format alone.
This converts a silent wrong result into a visible refusal, which is the
project's existing pattern for every other unusable rule input.

**Not taken:** changing the sentinel encoding, which costs compatibility with
every rule file already in use and puts a second encoding convention beside
the one that already confuses readers of this schema.

**Assumption:** that refusing is acceptable behaviour.
A user whose data genuinely holds the text `<NA>` cannot write a rule for it
and will be told why.
If that is not acceptable, changing the encoding is the only option that
actually works.

## D3. `author`: make it settable, defaulting to the OS account (memo 4, option B)

Every rule minted by Browse values or Spellcheck records
`Sys.info()[["user"]]`, which lands in `recodes_master.csv` and therefore in
any shared export bundle.
On a managed machine that is an employee identifier the user never sees before
sharing.

**Taken:** a session-scoped author, defaulting to the OS account name, set
through one shared helper that replaces the five inline `Sys.info()` calls.
It keeps the provenance value the column was added for and makes the
identifier visible before it is shared, which is the actual complaint.
While those five sites are being touched, the four that do not wrap
`Sys.info()` are wrapped: it is documented as possibly returning NA elements on
some platforms, and only `mod_normalize.R` guards against that today.

**Not taken:** dropping the value to a constant, which the memo calls
defensible and smaller.
That remains the cheap reverse if the settable field is more than the field is
worth.

## D4. The cluster cap pins: behaviour tests, no value pin (memo 5, option A)

`PAIRWISE_CLUSTER_CAP` is pinned to 1000 by a literal assertion, which this
project's own testing rule discourages, while `MAX_CLUSTER_CARDS` is not
pinned at all: raising it to a million passes the whole suite.

**Taken:** delete the literal pin, cover both caps by behaviour tests at their
shipped values, and record the numbers in a comment above the constants, since
they are a performance decision rather than a contract.

## D5. Per-cluster input ids: hash the member set, do not install `shinytest2` (memo 6, option A)

A hypothesis that cannot be settled without a browser: per-cluster
`exclude_<cid>` and `target_<cid>` inputs may outlive the cluster they belong
to when the threshold, algorithm or variable changes, which would mean Apply
excluding members the user never ticked.

**Taken:** key those ids on a hash of the member set (`digest` is already a
dependency) rather than on a cluster index, which makes a stale tick
unreachable whether or not the browser still sends it.
The fix is smaller than the test that would prove the bug exists, and it closes
the defect either way.

**Not taken:** installing `shinytest2`, which would also need Amelia's
approval as an install.
One browser-shaped question does not justify a browser in CI; revisit when
there is a second.

## D6. Recat regex terms: one engine, base R's (memo 7, option A)

`(\w+\s*)+!` as a recat regex term took 303 seconds on a 41-character value
and did not finish on a longer one, and nothing can interrupt it.
Recat terms are the project's one remaining ICU regex path; everything else
moved to base R's engine, which does not have this behaviour.

**Taken:** move recat regex terms to base R's engine too, so the app has one
regex engine throughout and `CLAUDE.md` no longer has to document an
exception.
The measurement says it turns 303 seconds into effectively nothing.

**Not taken:** a timeout or a dependency on a bounded engine, either of which
costs more and buys less.

**Assumption the memo flagged, and the one real risk here:** that no saved
recat rule file in use relies on an ICU-only construct.
Nothing in the repository does, and the bundled examples ship no recat file at
all.
Amelia settled this on 2026-12-08: asked whether recat CSVs outside the
repository might rely on such a construct, she answered "not anything worth
mentioning", so no saved rule file is at risk and the engine change carries no
compatibility cost.
It remains the decision whose effect reaches furthest, because it changes the
meaning of a saved rule rather than only its speed, so the first pass still
comes back to her before it merges.

## D7. `cld2` and `wordcloud2`: move both to `Suggests` (memo 1, option A)

The code and tests treat both as optional, but `cld2` is declared under
`Imports`, which is demonstrably false, and `wordcloud2` was required in
practice until its unguarded UI call was fixed in November.

**Taken:** move both to `Suggests` and keep the runtime guards.
The memo recommended the smaller option C while the word cloud was still
unguarded, and said to take A instead once it was guarded.
It is guarded now, so A is the recommendation as written.

**Unverified assumption, which is why this one is checked on CI rather than
asserted:** that `setup-r-dependencies` installs `Suggests` as well as hard
dependencies.
The memo read the `"all"` default out of the action definition but did not
confirm what `"all"` expands to.
If it does not, CI loses both packages and the suite's count changes, which
the CI run after the change will show.

## Defects fixed alongside these, where no decision was needed

These were confirmed by measurement in October and November and recorded in
`TODO.md`; they need no choice from Amelia, only the work.

- A second Excel upload is handed the FIRST workbook's sheet name, and the old
  dataset silently stays loaded behind a "Sheet not found" notification.
- A latin-1 or invalid-UTF-8 file cannot be loaded at all, behind an
  unreadable `nchar()` error, with no usable message.
- `read_dataset()` marks invalid bytes as `UTF-8`, so every downstream
  `tolower()` throws and `apply_recodes()` aborts entirely.
- Invalid UTF-8 makes four clustering algorithms hang inside stringdist's C
  code where `setTimeLimit()` cannot interrupt them.
- `cluster_strings()` fails outright on a value shorter than `q` under `cosine`
  and sometimes `jaccard`, because igraph refuses an adjacency matrix holding
  NA.
- `merge_recat_rules()` still matches the stored `recat_id`, the same stale-id
  class of bug that was fixed for recodes in November.
- Duplicate column names apply to the first column only, silently, with no
  validation issue.
