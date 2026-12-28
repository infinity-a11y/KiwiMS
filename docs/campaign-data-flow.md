# How an analysis becomes part of a campaign

*Written for: anyone who needs to know what a campaign file holds, where each
number in it came from, and what it would take to reproduce it. No R needed.*

A campaign is one file (`.kiwicamp`). It is a SQLite database, and it is the
operator's: KiwiMS never stores one for you, never syncs it and never has more
than one open.

This document covers the one join that matters — how a finished analysis of a
single plate ends up as rows a campaign can rank — and what that leaves
behind for reproducibility.

---

## 1. The two databases are not the same kind of thing

| | Analysis database (`.db`) | Campaign file (`.kiwicamp`) |
|---|---|---|
| Covers | one deconvolution run | the whole screen |
| Written by | Conversion / Deconvolution | the Campaign tab |
| Holds | spectra, peaks, every fitted curve | the handful of numbers per compound that rank |
| Size | tens to hundreds of MB | hundreds of KB |
| Lifetime | as long as you keep the raw data | the project |

A campaign does **not** contain, reference, or need the analysis database to
keep working. It records *where that database was and what it hashed to*, and
copies out the results. Delete the analysis database and the campaign still
ranks; you simply can no longer go back to the spectra behind a number.

## 2. The merge, step by step

Registration happens on **Campaign → Results → Experiments**, with a finished
conversion open in the Conversion tab. It is two separate steps, and the split
is deliberate.

### Step 1 — summarise (no database involved)

The conversion module ends with a deeply nested result structure: fits,
spectra, bootstrap samples, plot data. Tens of megabytes for a full plate, and
shaped for the result screen rather than for comparison.

`summarise_run()` flattens it to four plain tables and does **all** unit
conversion here:

- **samples** — the configuration rows as the run actually used them
- **binding** — one measured point per sample × protein–compound complex
- **kinetics** — the headline row: one per experiment × protein × compound
- **kobs** — the per-concentration rate behind each fit, so a campaign can
  redraw a binding curve without reopening the run

Nothing is written yet, and nothing about this step depends on a campaign
existing. That is what makes it testable.

### Step 2 — register (one transaction)

`register_experiment()` writes those tables into the campaign, all inside a
single transaction: either the whole experiment lands or none of it does.

The experiment is keyed by a **name that must be unique within the campaign**.
Registering the same plate twice is refused by the database rather than
silently doubling that compound's weight in the ranking.

### Units: everything is stored in SI

Each plate declares its own units — one in nM and minutes, the next in µM and
seconds — and the fits come back in whatever was declared. Ranking compounds
across plates needs one scale, so the campaign stores:

| Quantity | Stored as |
|---|---|
| Concentration | M |
| Time | s |
| k<sub>inact</sub> | 1/s |
| K<sub>I</sub> | M |
| k<sub>inact</sub>/K<sub>I</sub> | 1/(M·s) |

The units the operator actually measured in are kept on the experiment row, so
a screen can still show the numbers the way they were recorded.

If a unit is missing or unrecognised, the value is stored **unscaled with its
unit recorded as absent**. That is deliberate: silently assuming molar would
put a nanomolar K<sub>I</sub> on the same axis as a molar one and rank the
compounds backwards.

### Compounds are matched by name

A result row says `"KWS-0042"`; the campaign's library has a compound of that
name. They are joined on the name, case- and whitespace-insensitive.

A result whose compound is not in the library still registers — with no
compound link. It ranks, but it will not appear in Library coverage. The fix
is to import the library before registering, not to rename anything
afterwards.

### Removing an experiment

Deleting an experiment row cascades: its samples, binding points, fits and
k<sub>obs</sub> rows all go with it, and the campaign records the removal in
its history. Nothing else in the campaign is touched — the library, the
targets and the plates are the campaign's, not the experiment's.

---

## 3. What is recorded for reproducibility

This is the part that makes a campaign worth keeping rather than a
spreadsheet. Every experiment row carries, alongside its results:

| Recorded | Why it is there |
|---|---|
| KiwiMS version | the build that produced the numbers |
| Full settings snapshot | every analysis parameter in force at the time |
| Peak tolerance, max. stoichiometry, preferred assignment | the three that decide what was called a hit, also stored on their own so they can be queried |
| Analysis database path **and SHA-256** | which file, and proof it has not changed since |
| Configuration path **and SHA-256** | same, for the sample sheet |
| Declared concentration and time units | so the numbers can be shown as measured |
| Operator, run date, instrument, method, buffer, temperature | the bench side of the record |
| Registered timestamp | when it entered the campaign |

**Campaign → Results → Experiments → Details** shows all of it for the
selected experiment, and compares that experiment's settings against the
campaign's own, so an experiment analysed under different parameters says so
rather than quietly skewing the ranking.

### The campaign's own settings

A campaign carries one settings snapshot of its own — what its experiments are
*supposed* to be analysed under. It is set when the campaign is created, and
the campaign gets a settings profile of its own (named `Campaign: <name>`)
which becomes active straight away, so the next run is analysed under it.

Your own profile is untouched and one click away in the Settings modal.

Three things keep this honest:

1. **Campaign → Settings** shows the campaign's values against the session's,
   listing only the rows that differ.
2. The registration panel warns before a run is added that was analysed under
   different parameters. It warns rather than blocks — getting a run in
   matters more — but it is never silent.
3. **Any settings change made while a campaign is open is written to the
   campaign's own history**, with the old and new values. That history is on
   Campaign → Overview → History, next to every other change to the file.

### The history

One append-only table. Targets added and edited, compounds added and removed,
libraries imported, plates planned, experiments registered and removed,
settings changed and applied — each with a UTC timestamp and the Windows
account that did it.

Nobody is being audited. It is the cheapest possible answer to *"why do these
two numbers differ"*.

---

## 4. Is this the right design?

Two alternatives were considered and rejected.

**Attaching the analysis database instead of copying from it.** SQLite can
`ATTACH` a second file and query across both. It would avoid the copy — and it
would make every campaign screen depend on a file that lives somewhere else,
on a drive that may not be mounted, that the operator is entitled to delete.
A campaign that stops opening because a six-month-old `.db` moved is worse
than one that cannot show you the spectra behind a number.

**Keeping the whole run.** Storing spectra and bootstrap samples would make a
campaign file hundreds of megabytes and would make every cross-experiment
query slow, to support an inspection that the analysis database already
supports better. The SHA-256 is the compromise: the campaign cannot show you
the spectrum, but it can prove which file to open and that it is the same one.

The current design holds. The one real cost is that a campaign cannot redraw
anything the summary did not keep — which is why `result_kobs` is copied even
though it is not strictly needed for ranking.

---

## 5. Trying it without instrument data

`dev/seed-campaign.R` writes the far end of this pipeline directly: targets
with structures, compound libraries, plates, and the kinetics a screen would
have produced. It goes through the app's own modules, so a seeded campaign
cannot drift away from one the app wrote.

```
Rscript dev/seed-campaign.R demo.kiwicamp --create --plates \
  --targets 3 --compounds 120 --libraries 2 --experiments 4 --seed 7
```

`KiwiMS_App/dev/fixtures/demo-campaign.kiwicamp` is exactly that command's
output, committed so the campaign interface can be opened straight after a
clone. It is a 1 MB SQLite file that git stores in about 280 KB; it is
committed **uncompressed**, because git compresses blobs itself and a
pre-gzipped file only adds an extraction step while saving nothing.

What this does **not** cover is registration itself — the step this document
is about. That one needs a real conversion run, and
`KiwiMS_App/dev/CAMPAIGN-TESTING.md` walks through it once with real data.
