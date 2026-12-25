# Testing the campaign module: one pass through everything

One campaign, built up from nothing, that ends having touched every tab the
module has. Work straight down. State accumulates on purpose — the last step
reads the trail left by all the others, so skipping a step upstream shows up
downstream as a missing row rather than as an error.

Every URL below was fetched before it was written down, and the byte counts
are what came back. Where a flag looks superfluous it is load-bearing, and
the line says why.

**The one part you cannot do from a download:** step 7, Results. Registering
an analysis reads the *live* Conversion tab, not a file, so it needs real
instrument data of yours that produces binding kinetics. Steps 1–6 and 8 need
nothing but the files below.

---

## 0. Before you start

All PowerShell. Two things bite immediately:

- **`curl` is not curl.** In PowerShell it aliases `Invoke-WebRequest`, which
  has no `-O` and reports `Invalid URI: The hostname could not be parsed` on
  a perfectly good URL. Every line here uses **`curl.exe`**, the real one, at
  `C:\Windows\System32\curl.exe`.
- **`mkdir -p` is not a thing.** PowerShell's `mkdir` takes no `-p`.

```powershell
mkdir ~\kiwi-testdata
cd ~\kiwi-testdata
```

Downloaded files are untrusted input. Keep them in that folder and nowhere
near anything you run.

### Get everything in one go

```powershell
# Structures
curl.exe -sS -o 6OIM.pdb https://files.rcsb.org/download/6OIM.pdb
curl.exe -sS -o 4G5J.pdb https://files.rcsb.org/download/4G5J.pdb
curl.exe -sS -o 6LU7.pdb https://files.rcsb.org/download/6LU7.pdb
curl.exe -sS -o 1LYZ.pdb https://files.rcsb.org/download/1LYZ.pdb
curl.exe -sS -o 6LU7.cif https://files.rcsb.org/download/6LU7.cif

# Sequences
curl.exe -sS -o 6OIM.fasta https://www.rcsb.org/fasta/entry/6OIM
curl.exe -sS -o 6LU7.fasta https://www.rcsb.org/fasta/entry/6LU7
curl.exe -sS -o 1LYZ.fasta https://www.rcsb.org/fasta/entry/1LYZ

# Compounds
curl.exe -sS -o ibrutinib2d.sdf "https://pubchem.ncbi.nlm.nih.gov/rest/pug/compound/cid/24821094/SDF"
curl.exe -sS -o ibrutinib3d.sdf "https://pubchem.ncbi.nlm.nih.gov/rest/pug/compound/cid/24821094/SDF?record_type=3d"
curl.exe -sS -o covalent.csv "https://pubchem.ncbi.nlm.nih.gov/rest/pug/compound/cid/24821094,10184653,71496458,9915743,71226662/property/Title,MolecularFormula,SMILES,MonoisotopicMass/CSV"
```

Check you got files and not error pages:

```powershell
Get-ChildItem | Select-Object Name, Length
```

| File | Bytes | Why this one |
|---|---|---|
| `6OIM.pdb` | 173,016 | KRAS G12C. One cysteine, inhibitor covalently bound, His-tag in the FASTA |
| `4G5J.pdb` | 478,548 | EGFR kinase domain. Author numbering far from sequence position, disordered loops |
| `6LU7.pdb` | 239,112 | SARS-CoV-2 Mpro. Twelve cysteines to rank; second chain is a 3-residue peptide |
| `1LYZ.pdb` | 145,962 | Lysozyme. Eight cysteines, every one in a disulfide |
| `6LU7.cif` | 326,399 | Same entry as mmCIF, to prove the second parser agrees with the first |
| `6OIM.fasta` | 232 | 1 record, 183 residues |
| `6LU7.fasta` | 606 | **2 records, and the peptide is first.** Used deliberately in 2c |
| `1LYZ.fasta` | 190 | 1 record, 129 residues |
| `ibrutinib2d.sdf` | 7,869 | Has `PUBCHEM_MOLECULAR_FORMULA`; coordinates are flat |
| `ibrutinib3d.sdf` | 8,548 | Real conformer, **no** formula tag |
| `covalent.csv` | 682 | Five covalent kinase inhibitors |

A file that is a few hundred bytes when the table says kilobytes is an error
page saved under the right name. That is a real failure mode, and step 8 uses
it on purpose.

---

## 1. Start the campaign

**Campaign → New screening campaign.** Call it `Covalent test`.

Go to **Overview → Summary** before adding anything. Every value box reads
zero. That empty state is worth seeing once so you recognise it later if
something silently fails to save.

---

## 2. Targets

### 2a. The simple case, where the answer is known

**Target → Targets → Add target.**

- Name: `KRAS G12C`
- Sequence: paste all of `6OIM.fasta`, `>` line included — it is handled
- Structure (PDB or mmCIF, optional): browse to `6OIM.pdb`
- **Add**

Expect a detail card with a sequence mass, a residue count, and `6OIM.pdb` as
the structure source.

**Target → Structure.** The protein draws with the network unplugged — do
unplug it if you want to prove it, the viewer is vendored, not fetched. Tick
**Cysteine**: *every* cysteine lights up, not just the interesting one. That
is deliberate and the manual says why.

**Target → Ligandability → Score cysteines.** One row:

| Column | Expect |
|---|---|
| In structure | 12 |
| Position | 26 |
| SASA | about 53 |
| Nearest ligand | **1.81** |

Position 26 against structure number 12 is the His-tag: the RCSB FASTA carries
`MKHHHHHHHDEVDGM` in front of the native protein and the structure does not.
The line above the table should say the structure matches the sequence for
100% of its residues.

A nearest-ligand distance near 1.8 Å means something is covalently bound to
that cysteine. That is the strongest statement a structure can make, and it
is worth reading before you read the score.

### 2b. Ranking, where there is something to rank

**Add target** again:

- Name: `SARS-CoV-2 Mpro`
- Sequence: the **second** record of `6LU7.fasta` — the 306-residue one
  headed `>6LU7_1|Chain A|3C-like proteinase`
- Structure: `6LU7.pdb`

Score it. Expect twelve cysteines with **Cys 145 first**, scoring about 0.34,
well clear of the next at 0.019, nearest ligand 1.79 Å. Cys145 is the
catalytic cysteine and the one N3 is bound to.

Now **Save to sites**, then open **Target → Sites**: twelve rows read
`structure` under Source and carry a Score and a Why. The other sixty-nine
candidate residues are still there, untouched, still reading `sequence`. Both
halves matter — the scores landed, and nothing else moved.

### 2c. The warning you want to see

**Add target** with the **wrong protein on purpose**:

- Name: `Mismatch check`
- Sequence: the **first** record of `6LU7.fasta` — the short peptide
- Structure: `4G5J.pdb`

Score it. Expect *Only 1% of the structure matches this target's sequence.
Check the file is the right protein before reading the ranking.*

Nothing is refused and the table still draws. That is the design: the module
tells you and lets you decide.

### 2d. The disulfide filter

**Add target**: `Lysozyme`, sequence from `1LYZ.fasta`, structure `1LYZ.pdb`.

Score it. All eight cysteines read `yes` under Disulfide, sort to the bottom,
and carry **no score at all** — but the measurements are still shown.

If any of them carried a score the filter would be broken. The model on its
own ranks the most exposed half of a cystine near the top, which is exactly
why the filter sits in front of it.

### 2e. mmCIF parity

**Add target**: `Mpro from mmCIF`, same sequence as 2b, structure `6LU7.cif`.

Score it and compare against 2b. Every number should match to the last
decimal. Two parsers, one answer.

### 2f. Editing and removing

- **Edit selected** on `Mismatch check` → change the Role, **Save**, check the
  detail card took it.
- **Remove selected** on `Mismatch check` → a confirmation naming the target.
  Afterwards **Sites** has lost that target's rows and no others.

---

## 3. The library

### 3a. A compound that carries its own drawing

**Library → Import**, choose `ibrutinib2d.sdf`, **Import into campaign**.

It arrives as **`24821094`** — PubChem's SDF title line is the CID, not the
name — with formula `C25H24N6O2` and monoisotopic mass 440.1961.

**Library → Structure**: it draws, and it draws *flat*, because the 2D
record's z coordinates are all zero. Try the **Draw as** choices.

Now import `ibrutinib3d.sdf` as a second library. It draws as a real
conformer — and carries **no formula**, because PubChem's 3D record ships
conformer metadata only. That contrast is the whole reason to download both.

### 3b. A spreadsheet, and the warhead guess

**Library → Import** → `covalent.csv`. All four columns map with nothing
renamed, and `Title` is the chemist's name rather than the CID.

Expect three hits out of five, and a toast reading *2 compound(s) have no
recognised warhead: choose one to get a mass shift.*

| Compound | Warhead | Monoisotopic mass |
|---|---|---|
| Ibrutinib | `acrylamide` | 440.1961 |
| Osimertinib | `acrylamide` | 499.2696 |
| Neratinib | `nitrile` | 556.1990 |
| Afatinib | — | 485.1630 |
| Acalabrutinib | — | 465.1913 |

That is the guess behaving as documented, not failing. It is a regular
expression over SMILES, not substructure matching: afatinib's acrylamide is
written with explicit geometry (`/C=C/C(=O)N`) and slips past; acalabrutinib
carries a butynamide, a different class; neratinib has both a nitrile and a
crotonamide, and the nitrile matched first.

> Ask PubChem for `SMILES`, not `CanonicalSMILES`. That property was renamed —
> a request for `CanonicalSMILES` still works but returns a column headed
> `ConnectivitySMILES`. KiwiMS reads both spellings, but `SMILES` is the one
> that will not move again next year.

### 3c. Compounds with no structure at all

**Library → Add**, type three names, one per line, **Add to campaign**.

They import. They do **not** appear in the Structure tab's picker, because
nothing gave them coordinates and KiwiMS will not invent any.

### 3d. Correcting an import

This is what 3b's two misses are for.

- Select afatinib → **Edit selected** → set Warhead to `acrylamide` → the mass
  shift appears.
- Type a value into **Mass shift [Da], if you know it** instead → it overrides,
  and the source is recorded as entered by hand.
- **Remove selected** takes out one compound.
- **Remove library** takes out all of them, and the dialogue says how many
  will go before you agree.

Remove one of the ibrutinib libraries and keep the rest; you want compounds
left for step 4.

---

## 4. Planning

**Plan → Design.** Pick a plate format, a concentration and its unit, a time
unit, a replicate count, and which compounds go on. The summary tells you how
many plates that comes to — change the replicate count and watch it move
before you commit.

**Save plates to campaign.**

- **Plan → Layout**: the plate map, well by well.
- **Plan → Plates** → **Plate sheet (print to PDF)**: the printable bench
  copy. Open it. It is the artefact somebody actually carries to the
  instrument, so check it is legible on paper, not just on screen.

---

## 5. Settings

**Settings → Analysis.**

- **Take from session** copies the Conversion tab's current parameters into
  the campaign, so the campaign records what its numbers were produced under.
- **Apply to session** pushes them back out and creates a profile called
  `Campaign: Covalent test`.

One thing to know before it surprises you: that profile **stays active after
the campaign is closed**. The session does not revert. If the Conversion tab
later behaves under parameters you do not remember choosing, this is why.

---

## 6. Overview again

**Overview → Summary.** The value boxes that all read zero in step 1 now
carry the targets, compounds and plates you added.

**Overview → History.** Every step above left an entry. Read it top to bottom
— it is the audit trail, and this is the one moment where you can check it
against what you just did from memory.

---

## 7. Results

**This step needs your own data.** Registering an analysis reads the live
Conversion tab, not a file, so there is nothing to download: it needs a real
run of yours that produces binding kinetics.

Run one through **Conversion** with binding kinetics, then **Results**. Before
you register, the panel reads *Run a conversion with binding kinetics on the
Conversion tab, then come back here to add it to the campaign.* After a run
it reads *N protein-compound complex(es) ready to register.*

**Add this analysis to the campaign** opens a dialogue for the traceability
fields — experiment name, run date, operator, purpose, instrument, method or
column, buffer. These are the instrument provenance; fill them as you would
for a real record, because that is what you are testing.

If the run used different parameters from the ones the campaign stored in
step 5, expect a line saying so. It does not block you — getting the run in
matters more — but it is never silent either.

Then check all four tabs: **Ranking**, **Potency**, **Coverage**,
**Experiments**. **Remove selected** on Experiments takes a run back out.

Compounds match back to the library **by name**, case- and
whitespace-insensitively. A name that does not match still ranks, it just
carries no chemistry — so if a ranked compound shows no mass shift, a name is
why.

---

## 8. Things that should fail

Each of these should produce a specific message, not a blank panel.

| Do this | Expect |
|---|---|
| Attach a `.pdb.gz` | the accepted-formats message — the extension reads as `gz` |
| Attach a text file renamed `.pdb` | `No atom records in that file.` |
| Attach a structure over 20 MB | a message naming the size and the limit |
| Attach the AlphaFold error page below | `No atom records in that file.` |
| Score a target with no structure | `That target has no structure stored.` |
| Save to sites with nothing scored | `Score a structure first.` |
| Save scores where no residue matches the sequence | a message saying no site matched |
| Import a library under a name already in use | a refusal naming the library |

To make the fourth one:

```powershell
curl.exe -sS -o broken.pdb "https://alphafold.ebi.ac.uk/files/AF-P00533-F1-model_v6.pdb"
```

No `-A`, so AlphaFold's file server serves a 403 HTML page and curl saves it
under the `.pdb` name: **134 bytes** rather than 772,334.

That is not a trick invented for this guide, it is the ordinary behaviour:
AlphaFold blocks curl's own user agent every time. The real download needs
the flag, and the version in the path moves:

```powershell
curl.exe -sS "https://alphafold.ebi.ac.uk/api/prediction/P00533" -o afdb.json
(Get-Content afdb.json | ConvertFrom-Json)[0].pdbUrl     # currently ..._v6.pdb
curl.exe -sS -A "Mozilla/5.0" -o AF-P00533.pdb "https://alphafold.ebi.ac.uk/files/AF-P00533-F1-model_v6.pdb"
```

It was `_v4` until recently, and a stale version number returns a 204-byte XML
`NoSuchKey` — not an error you would notice. Read `pdbUrl` out of the API
rather than trusting any version written down here, including this one.

`AF-P00533.pdb` is also worth adding as a target in its own right: a predicted
structure has no ligands at all, so every Nearest ligand reads blank, which is
the correct answer and a different code path from steps 2a–2e.
