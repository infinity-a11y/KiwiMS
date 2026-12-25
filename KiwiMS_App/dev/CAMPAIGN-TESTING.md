# Testing the campaign module by hand

Everything below was run on this machine before it was written down. Where a
command has a flag that looks superfluous, it is there because the command
fails without it — each one says why.

All of it is PowerShell. Two things bite immediately if you forget them:

- **`curl` is not curl.** In PowerShell it is an alias for
  `Invoke-WebRequest`, which has no `-O` and reports
  `Invalid URI: The hostname could not be parsed` on a perfectly good URL.
  Every line here uses **`curl.exe`**, the real one, which ships with Windows
  at `C:\Windows\System32\curl.exe`.
- **`mkdir -p` is not a thing.** `mkdir` in PowerShell takes no `-p`.

Make somewhere to put the files:

```powershell
mkdir ~\kiwi-testdata
cd ~\kiwi-testdata
```

Downloaded files are untrusted input. Keep them in that folder and nowhere
near anything you run.

---

## 1. Proteins

### 1.1 Structures from the RCSB

Four files, chosen because each one tests something different.

```powershell
curl.exe -sS -o 6OIM.pdb https://files.rcsb.org/download/6OIM.pdb   # KRAS G12C, one cysteine
curl.exe -sS -o 4G5J.pdb https://files.rcsb.org/download/4G5J.pdb   # EGFR kinase domain, numbered from 695
curl.exe -sS -o 6LU7.pdb https://files.rcsb.org/download/6LU7.pdb   # SARS-CoV-2 Mpro, twelve cysteines
curl.exe -sS -o 1LYZ.pdb https://files.rcsb.org/download/1LYZ.pdb   # lysozyme, eight cysteines, all in disulfides
```

| File | Size | What it is for |
|---|---|---|
| `6OIM.pdb` | 173 KB | The simple case. One cysteine, covalently bound inhibitor, His-tag in the FASTA |
| `4G5J.pdb` | 479 KB | Author numbering far from sequence position, and disordered loops |
| `6LU7.pdb` | 239 KB | Twelve cysteines to rank; a second chain that is a three-residue peptide |
| `1LYZ.pdb` | 146 KB | Every cysteine is in a disulfide. Nothing should be scored |

The same entries as mmCIF, to check the second parser agrees with the first:

```powershell
curl.exe -sS -o 6OIM.cif https://files.rcsb.org/download/6OIM.cif
curl.exe -sS -o 6LU7.cif https://files.rcsb.org/download/6LU7.cif
```

### 1.2 Sequences

```powershell
curl.exe -sS -o 6OIM.fasta https://www.rcsb.org/fasta/entry/6OIM
curl.exe -sS -o 4G5J.fasta https://www.rcsb.org/fasta/entry/4G5J
curl.exe -sS -o 6LU7.fasta https://www.rcsb.org/fasta/entry/6LU7
```

`-o 6OIM.fasta` rather than `-O`: the URL has no file name in it, so `-O`
saves a file called `6OIM` with no extension.

**6LU7's FASTA has two records, and the first one is the inhibitor peptide,
not the protease.** That is not a mistake in these instructions — it is the
most useful file in the set, because KiwiMS only ever reads the first record
and this is what a genuinely mismatched sequence looks like. Use it
deliberately in test 2.4.

### 1.3 A predicted structure from AlphaFold

```powershell
curl.exe -sS "https://alphafold.ebi.ac.uk/api/prediction/P00533" -o afdb.json
curl.exe -sS -A "Mozilla/5.0" -o AF-P00533.pdb "https://alphafold.ebi.ac.uk/files/AF-P00533-F1-model_v6.pdb"
```

Two things will catch you here, and they are unrelated to each other.

**`-A "Mozilla/5.0"` is required on the second line and only the second
line.** AlphaFold's file server blocks curl's own user agent — every time,
not intermittently — and returns a 134-byte HTML 403 page. With `-O` that
page is saved under the `.pdb` name, and KiwiMS then rejects it with
`No atom records in that file.`, which is a true statement about a file you
thought was a structure. The real file is about 772 KB.

**The `_v6` is a version that will move.** It was `_v4` until recently, and
a stale version number returns a 204-byte XML `NoSuchKey` rather than an
error you would notice. That is what `afdb.json` is for — the first command
fetches it and `pdbUrl` inside it is the current URL. Read it from there
rather than trusting the line above:

```powershell
(Get-Content afdb.json | ConvertFrom-Json)[0].pdbUrl
```

---

## 2. Targets, structure and ligandability

### 2.1 A target with a structure

1. **Campaign → New screening campaign.** Any name.
2. **Target → Add target.** Name it `KRAS G12C`.
3. Paste the sequence from `6OIM.fasta` (the whole file; the `>` line is
   handled).
4. Browse to `6OIM.pdb`.
5. **Add.**

Expect: a detail card with a sequence mass, a residue count, and
`6OIM.pdb` as the structure source.

### 2.2 The viewer

**Target → Structure.** The protein draws without touching the network —
disconnect the machine if you want to prove it. Tick **Cysteine**: every
cysteine lights up, not one. That is deliberate and is explained in the
manual.

### 2.3 Ligandability, the case where the answer is known

**Target → Ligandability → Score cysteines.**

Expect one row, Cys 12, and:

| Column | Expected |
|---|---|
| In structure | 12 |
| Position | 26 |
| SASA | around 53 |
| Nearest ligand | **1.81** |

Position 26 against structure number 12 is the His-tag: the RCSB FASTA
carries `MKHHHHHHHDEVDGM` in front of the native protein and the structure
does not. The line above the table should say the structure matches the
sequence for 100% of its residues.

A nearest-ligand distance of about 1.8 Å means something is covalently bound
to that cysteine. That is the strongest thing a structure can tell you, and
it is worth reading before the score.

### 2.4 The warning you want to see

Add a second target with **`4G5J.pdb` but `6LU7.fasta`'s sequence** — the
wrong protein on purpose. Score it.

Expect a line reading *Only 1% of the structure matches this target's
sequence. Check the file is the right protein before reading the ranking.*
Nothing is refused; the table still draws. That is the design.

### 2.5 Ranking, where there is something to rank

Add `SARS-CoV-2 Mpro` with `6LU7.pdb` and the **second** record of
`6LU7.fasta` (the 306-residue one).

Expect twelve cysteines, **Cys 145 first**, with a score around 0.34 — well
clear of the next one at 0.019 — and a nearest ligand at 1.79 Å. Cys145 is
the catalytic cysteine and the one N3 is bound to.

Then **Save to sites**, and check **Target → Sites**: twelve rows now say
`structure` in Source and carry a score and a Why; the other sixty-nine
candidate residues are untouched.

### 2.6 The disulfide filter

Add a target with `1LYZ.pdb` and lysozyme's sequence. Score it.

Expect all eight cysteines marked `yes` under Disulfide, sorted to the
bottom, with **no score at all**. The measurements are still there. If any
of them carried a score the filter would be broken — the model itself ranks
the most exposed half of a cystine first, which is why the filter sits in
front of it.

### 2.7 mmCIF parity

Add the same protein twice, once from `6LU7.pdb` and once from `6LU7.cif`.
Score both. Every number should match to the last decimal.

### 2.8 Editing and removing

- **Edit selected** on a target: change the gene name, press Save, check the
  detail card.
- **Remove selected**: a confirmation dialogue naming the target. After
  removing, **Sites** loses that target's rows.

---

## 3. Compounds

### 3.1 A library with coordinates

PubChem, as an SDF with a real 3D conformer:

```powershell
curl.exe -sS -o ibrutinib3d.sdf "https://pubchem.ncbi.nlm.nih.gov/rest/pug/compound/cid/24821094/SDF?record_type=3d"
curl.exe -sS -o ibrutinib2d.sdf "https://pubchem.ncbi.nlm.nih.gov/rest/pug/compound/cid/24821094/SDF"
```

Import `ibrutinib2d.sdf` first. Expect the compound to arrive as **`24821094`**
— PubChem's SDF title line is the CID, not the name — with formula
`C25H24N6O2` and a monoisotopic mass of 440.1961.

Then **Library → Structure**: the compound draws, flat, because the 2D
record's coordinates are all z = 0. Import `ibrutinib3d.sdf` as a second
library and it draws as a real conformer — but with **no formula**, because
PubChem's 3D record carries only conformer metadata. That contrast is the
point of downloading both.

Rename either one under **Edit selected**.

### 3.2 A compound with no drawing

**Library → Add**, type three names, one per line. They import. They do not
appear in the Structure tab's picker, because nothing gave them
coordinates and KiwiMS will not invent any.

### 3.3 A library as a spreadsheet

Any CSV with `Name`, `SMILES` and `Formula` columns exercises the warhead
guess, which reads the warhead class off the SMILES string. The column names
KiwiMS recognises are listed in [FILE-FORMATS.md](FILE-FORMATS.md).

A ready-made one, straight out of PubChem, needs no account and no vendor
registration:

```powershell
curl.exe -sS -o covalent.csv "https://pubchem.ncbi.nlm.nih.gov/rest/pug/compound/cid/24821094,10184653,71496458,9915743,71226662/property/Title,MolecularFormula,SMILES,MonoisotopicMass/CSV"
```

Five covalent kinase inhibitors — ibrutinib, afatinib, osimertinib,
neratinib, acalabrutinib. All four columns map with nothing renamed, and
`Title` is the chemist's name rather than the CID, which an SDF's title line
is not.

Ask for `SMILES`, not `CanonicalSMILES`. PubChem renamed that property: a
request for `CanonicalSMILES` still works but returns a column headed
`ConnectivitySMILES`. KiwiMS recognises both spellings, but `SMILES` is the
one that will not change again next year.

What you should see, and it is not five out of five:

| Compound | Warhead guessed | Mass shift |
|---|---|---|
| Ibrutinib | `acrylamide` | 440.1961 |
| Osimertinib | `acrylamide` | 499.2696 |
| Neratinib | `nitrile` | 556.1990 |
| Afatinib | — | none |
| Acalabrutinib | — | none |

Three hits, one arguable and two misses, with a toast reading *2 compound(s)
have no recognised warhead: choose one to get a mass shift.* That is the
guess behaving as documented rather than failing: it is a regular expression
over the SMILES string, not substructure matching. Afatinib's acrylamide is
written with explicit geometry (`/C=C/C(=O)N`) and slips past; acalabrutinib
carries a butynamide, which is a different warhead class; neratinib has both
a nitrile and a crotonamide and the nitrile matched first.

This is the case to use for testing **Edit selected**: set afatinib to
`acrylamide` by hand and watch the mass shift appear.

Vendor fragment libraries (Enamine, Life Chemicals) are the realistic case
but their download URLs move and most want a registration, so none is
quoted here.

### 3.4 Correcting an import

Click a compound, **Edit selected**, change the warhead from the drop-down.
The mass shift should recompute. Type a mass shift by hand instead and it
should override, with the source recorded as entered by hand.

**Remove selected** takes out one compound; **Remove library** takes out all
of them. Both ask first, and the library dialogue says how many compounds
will go.

---

## 4. The rest of the campaign

### 4.1 Planning

**Plan → Design.** Pick a plate format, a concentration, a replicate count.
The summary says how many plates. **Save plan**, then **Plates → Download
sheet** for the printable bench copy.

### 4.2 Registering a result

Needs a finished deconvolution. Run one through the Conversion and
Deconvolution tabs, then **Results → Register experiment** and point it at
the deconvolution database and its config file.

Compounds match back to the library **by name**, case- and
whitespace-insensitively. A name that does not match still ranks; it just
carries no chemistry. If a ranked compound shows no mass shift, that is the
reason.

### 4.3 Settings profiles

**Settings → Apply to session** creates a profile called
`Campaign: <name>`. It stays active after the campaign is closed — the
session does not revert. Worth knowing before you wonder why the Conversion
tab is running under parameters you did not choose.

---

## 5. Things that should fail

Each of these should produce a specific message, not a blank panel.

| Do this | Expect |
|---|---|
| Attach a `.pdb.gz` | the accepted-formats message — the extension is read as `gz` |
| Attach a text file renamed `.pdb` | `No atom records in that file.` |
| Attach a structure over 20 MB | a message naming the size and the limit |
| Attach the AlphaFold 134-byte error page | `No atom records in that file.` |
| Score a target with no structure | `That target has no structure stored.` |
| Save to sites with nothing scored | `Score a structure first.` |
| Save scores for a structure whose residues are not in the sequence | a message saying no site matched |
| Import a library under a name already in use | a refusal naming the library |

A quick way to make the fourth one:

```powershell
curl.exe -sS -o broken.pdb "https://alphafold.ebi.ac.uk/files/AF-P00533-F1-model_v4.pdb"
```

No `-A`, so AlphaFold serves the HTML error page and curl saves it under the
`.pdb` name. 134 bytes rather than 316,466.
