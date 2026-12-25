# File formats for a covalent screening campaign

What the formats are, which ones carry what, and which ones KiwiMS reads today.

Legend in the "KiwiMS" column:

| Mark | Meaning |
|---|---|
| **reads** | KiwiMS imports this today |
| **writes** | KiwiMS produces this today |
| *could* | nothing new would need installing to support it |
| — | not supported, and supporting it would mean a new dependency |

---

## 1. Compounds and libraries

### The short answer on SDF

**Yes — SDF is the standard.** If a vendor sends you a screening library, it
arrives as an SDF, almost always zipped. Enamine, Life Chemicals, ChemDiv,
OTAVA, MedChemExpress and PubChem all ship SDF. It is the only compound format
that carries structure *and* arbitrary named data fields in one file, which is
why it became the exchange format for catalogues: the vendor puts the catalogue
number, purity, plate, well, MW and whatever else they track into named fields
alongside the molecule.

An SDF is a concatenation of records separated by a line reading `$$$$`. Each
record is:

```
Ibrutinib                      <- line 1: the title, usually the compound name
  -OEChem-12242607...          <- line 2: program/timestamp
                               <- line 3: comment (usually blank)
 57 61  0     1  0  0 ...V2000 <- counts line: 57 atoms, 61 bonds
   -7.6602  -1.7062  -0.1885 O <- one line per atom: x, y, z, element
   ...
  1 24  1  0  0  0  0          <- one line per bond
M  END                         <- end of the connection table
>  <PUBCHEM_COMPOUND_CID>      <- named data field
24821094

>  <PUBCHEM_MOLECULAR_FORMULA>
C25H24N6O2

$$$$                           <- end of record
```

Two things follow from that structure, and both matter here:

1. **The atom block has x, y, z for every atom.** Whether those coordinates are
   meaningful 3D or a flat 2D drawing depends on the source. PubChem's default
   SDF has `z = 0.0000` on every atom — a flat diagram. PubChem's
   `?record_type=3d` has a real conformer. Vendor catalogue SDFs are usually 2D.
2. **The data fields are free-form.** There is no standard for what a field is
   called, which is why KiwiMS matches your column names against a list of
   synonyms rather than requiring exact names.

KiwiMS keeps the title line, the data fields **and** the connection table
through `M  END`. The stored block is what drives **Library → Structure**: NGL
parses a molblock directly, so a compound imported from an SDF is drawn from
the coordinates its own vendor supplied. A compound added by name or from a
SMILES list has no coordinates and gets no drawing — KiwiMS does not invent
one, because a fabricated conformer shown beside a real protein structure
reads as a binding pose.

Two practical notes from importing real PubChem files:

- **PubChem's SDF title line is the CID, not the name.** `24821094` imports as
  the compound's name, not "Ibrutinib". Rename it under **Library → Edit
  selected**, or import the property CSV instead, whose `Title` column is the
  chemist's name.
- **The 3D record type carries no formula.** `?record_type=3d` returns only
  conformer metadata — `PUBCHEM_CONFORMER_*`, `PUBCHEM_SHAPE_*` and so on. The
  formula, molecular weight and exact mass are in the **2D** record. If you
  want both a real conformer and a mass shift, import the 2D SDF for the
  numbers, or supply the formula yourself.

### Compound formats in general

| Format | Extension | Carries | Does not carry | KiwiMS |
|---|---|---|---|---|
| **SDF** (structure-data file) | `.sdf`, `.sd` | Atoms, bonds, coordinates, stereo, charges, plus any number of named data fields; many molecules per file | Nothing much — this is the richest exchange format | **reads**, coordinates included |
| **MOL / molfile** | `.mol` | Exactly as an SDF record, but one molecule and no data fields | Multiple molecules | **reads** |
| **SMILES** | `.smi`, `.smiles` | Connectivity, stereochemistry, charges, as one line of text per molecule, usually with an identifier after a space | **No coordinates at all**; no conformer, no 3D | **reads** |
| **InChI** | in a field or `.inchi` | A canonical, layered string identifier | Not meant for drawing; not a structure format | stored if present |
| **InChIKey** | — | A 27-character hash of the InChI. The lookup key between databases | Nothing structural — it is a fingerprint, not reversible | stored if present |
| **CSV / TSV** | `.csv`, `.tsv`, `.txt` | Whatever columns the vendor chose: name, catalogue ID, SMILES, formula, MW, plate, well, purity, lot | No connection table unless a SMILES column is present | **reads** |
| **Excel** | `.xlsx`, `.xls` | As CSV; what vendors send when the list is small or hand-curated | As CSV | **reads** |
| **MOL2** (Tripos) | `.mol2` | Atoms, bonds, 3D coordinates, partial charges, Sybyl atom types | Named data fields | *could* (NGL parses it) |
| **PDBQT** | `.pdbqt` | AutoDock's receptor/ligand format: coordinates, Gasteiger charges, atom types, torsion tree | Bond orders. Only useful for docking | — |
| **V3000 molfile** | `.sdf`, `.mol` | Same as V2000 but without the 999-atom limit and with richer features | — | partially (the field reader works; a V3000 atom block differs) |
| **CDX / CDXML** | `.cdx`, `.cdxml` | ChemDraw's native drawing format | A chemist's drawing, not a data exchange format | — |
| **SLN, InChI=1S strings, CML** | various | Legacy or niche | — | — |

### Which to ask a vendor for

- **SDF** if you want everything in one file, and because it is what they
  already have. Ask for 3D SDF explicitly if you care about conformers — the
  default is 2D.
- **CSV or XLSX** if all you need is name, formula, mass, plate and well. For
  KiwiMS this is often the better choice, because the one number the module
  actually needs is the monoisotopic mass shift, and that comes from the
  formula.
- **SMILES** if you intend to compute properties yourself. Note that a SMILES
  list alone can never give you a 3D view.

### Column names KiwiMS recognises

The importer normalises headers (lower-cased, spaces/underscores/dots removed)
and matches against synonyms, so `Catalog_ID`, `catalog id` and `CatalogID` are
one thing. First match wins, and a column already claimed is not offered again.

| Campaign field | Header synonyms recognised |
|---|---|
| `name` | name, compoundname, compound, compoundid, id, identifier, productname, molname, moleculename, **title**, label |
| `catalogue_id` | catalogueid, catalogid, catalognumber, catno, cat, sku, productid, productnumber, vendorid, enaminid, idnumber |
| `smiles` | smiles, canonicalsmiles, connectivitysmiles, isomericsmiles, structure, smi |
| `inchikey` | inchikey, inchi key, standardinchikey |
| `formula` | formula, **molecularformula**, molformula, chemicalformula, empiricalformula |
| `mw_avg` | mw, **molecularweight**, molweight, averagemass, averagemw, mwavg, formulaweight, fw |
| `mw_monoiso` | **monoisotopicmass**, monoisotopicweight, exactmass, monoisotopic, mwmonoiso |
| `warhead` | warhead, electrophile, warheadclass, reactivegroup, electrophileclass, chemotype, warheadtype |
| `delta_mass_monoiso` | deltamass, massshift, adductmass, deltamassmonoiso, modificationmass |
| `plate_barcode` | platebarcode, plate, plateid, plateidentifier, barcode, plateno, platename |
| `well` | well, wellposition, wellid, position, wellno |
| `stock_conc` | stockconcentration, stockconc, concentration, conc, stockmm |
| `stock_unit` | stockunit, concentrationunit, concunit, unit |
| `purity` | purity, puritypercent, purityhplc |
| `lot` | lot, lotnumber, batch, batchnumber |

The bolded ones are exactly what PubChem's property CSV returns, which is why
that file imports with no manual mapping.

A leading `PUBCHEM_` is stripped before matching, so `PUBCHEM_MOLECULAR_FORMULA`,
`PUBCHEM_MOLECULAR_WEIGHT` and `PUBCHEM_EXACT_MASS` map to `formula`, `mw_avg`
and `mw_monoiso` without you renaming anything.

`connectivitysmiles` is in the list because PubChem renamed the property:
asking its REST API for `CanonicalSMILES` returns a column headed
`ConnectivitySMILES`, while a CSV saved a year ago still says
`CanonicalSMILES`. Both import. Asking for plain `SMILES` avoids the
question entirely and is what the testing guide does.

Columns not in this list are **dropped** — a vendor sheet can carry forty
columns of assay history, and carrying them in would mean a schema that changes
with every supplier.

### The one number that matters

Everything above is context for `delta_mass_monoiso`: the mass the protein gains
when the compound binds covalently. It is not the compound's mass. For a
chloroacetamide the adduct loses HCl, for a sulfonyl fluoride it loses HF, for
an NHS ester it loses C4H5NO3, and for a Michael acceptor nothing is lost at
all. KiwiMS derives it from the formula plus the warhead class; if neither a
formula nor a SMILES is present, it cannot, and the import tells you so.

---

## 2. Proteins and structures

| Format | Extension | What it is | Limits | KiwiMS |
|---|---|---|---|---|
| **PDB** (legacy) | `.pdb`, `.ent` | Fixed-width 80-column text, one line per atom. The format everyone can read | Hard limits: 99,999 atoms, one-character chain IDs, 62 chains. Large modern entries have **no .pdb at all** | **reads** |
| **mmCIF / PDBx** | `.cif`, `.mmcif`, `.mcif` | The current PDB standard. Tag-value, no column limits, no size ceiling | Verbose; ~20% larger than the equivalent PDB | **reads** |
| **BinaryCIF** | `.bcif` | mmCIF encoded as MessagePack. Small and fast, used by web viewers | **Binary** — not human readable | — (refused by design) |
| **MMTF** | `.mmtf` | A compact binary format RCSB used to serve | **Retired** by RCSB in 2024; do not build on it | — |
| **PDBQT** | `.pdbqt` | PDB plus charges and AutoDock atom types | Docking only | — |
| **FASTA** | `.fasta`, `.fa`, `.faa` | Sequence only: a `>` header line then residues | No coordinates, no structure | **reads** (pasted) |
| **mmJSON** | `.json` | PDBj's JSON rendering of mmCIF | Niche | — |

KiwiMS accepts `.pdb`, `.ent`, `.cif`, `.mmcif`, `.mcif`, up to **20 MB**, and
requires the file to contain actual atom records (`ATOM`/`HETATM` for PDB, an
`_atom_site` loop for mmCIF). Structures are stored inside the campaign file as
a BLOB and drawn from there — **nothing is ever fetched from the network**.

### Where to get them

| Source | URL pattern | Notes |
|---|---|---|
| RCSB | `https://files.rcsb.org/download/{ID}.pdb` or `.cif` | The primary source |
| PDBe | `https://www.ebi.ac.uk/pdbe/entry-files/download/pdb{id-lowercase}.ent` | The easiest source of a real `.ent` |
| AlphaFold | `https://alphafold.ebi.ac.uk/api/prediction/{UNIPROT}` → use the `pdbUrl` it returns | Do **not** hardcode a version; `model_v4` is dead, current is v6. The file host needs a browser user agent or it returns 403 |
| UniProt | `https://rest.uniprot.org/uniprotkb/{ACC}.fasta` | Canonical full-length sequence |
| RCSB FASTA | `https://www.rcsb.org/fasta/entry/{ID}` | The construct as crystallised, per chain |

### PDB versus mmCIF, practically

Take `.pdb` when you can: it is smaller, every tool reads it, and residue
numbering is easy to eyeball. Take `.cif` when the entry is large — ribosomes,
viral capsids and big assemblies exist **only** as mmCIF, and RCSB returns an
HTML 404 page rather than an error if you ask for a `.pdb` that was never made.

A caution that applies to both: residue numbering in a structure file is the
*author's* numbering, which frequently does not match the UniProt sequence
position — tags, truncated constructs and missing loops all shift it. A
cysteine called Cys481 in a paper may be a different number in the file.

---

## 3. Mass-spectrometry data

This is where KiwiMS actually starts. Detection is by extension plus one
`stat()`, not by sniffing content — the only ambiguous case is `.raw`, where a
**directory** means Waters and a **file** means Thermo.

| Format | Extension | Vendor / origin | KiwiMS |
|---|---|---|---|
| **Thermo RAW** | `.raw` (a *file*) | Thermo Orbitrap, Q Exactive, Exploris | **reads** |
| **Waters RAW** | `.raw` (a *directory* of `_FUNC001.DAT` etc.) | Waters Synapt, Xevo | **reads** |
| **mzML** | `.mzml`, `.mzml.gz` | The HUPO-PSI open standard; what msconvert produces | **reads** |
| **mzXML** | `.mzxml` | The older open standard, superseded by mzML | **reads** |
| **Agilent** | `.d` (a directory) | Agilent 6200/6500 TOF | — (convert with msconvert first) |
| **Bruker** | `.d`, `.baf`, `.tdf` | Bruker timsTOF, maXis | — |
| **Sciex** | `.wiff`, `.wiff2` | Sciex TripleTOF | — |
| **mzData** | `.mzdata` | Obsolete PSI format | — |
| **MGF** | `.mgf` | Peak lists for database search | — (not an intact-mass format) |
| **imzML** | `.imzml` + `.ibd` | Imaging MS | — |
| **netCDF / ANDI** | `.cdf` | Ancient universal exchange | — |

**If your instrument is not on the list**: convert to mzML with
[msconvert](https://proteowizard.sourceforge.io/) from ProteoWizard. It reads
every vendor format above and is the standard first step. Use
`msconvert --mzML --64 --zlib yourfile.d`.

### Deconvolution output

| Format | Extension | What it is |
|---|---|---|
| UniDec result files | `_rawdata_unidecfiles/` folder | Per-sample deconvolution output |
| KiwiMS result database | `.db` | SQLite, one per analysis run |
| **Campaign file** | `.kiwicamp` | SQLite. Targets, library, plates, experiments, settings, event history — the whole screen in one file |

The campaign extension is deliberately distinct from `.db` so a campaign is not
mistaken for a per-run result database in a file dialog.

---

## 4. Covalent-chemistry reference data

Not formats KiwiMS reads, but the files you will meet looking for test data or
ground truth.

| Source | Format | Size | URL |
|---|---|---|---|
| **CovPDB** — covalent complexes with HET code, UniProt, SMILES, modified residue, warhead class | TSV | 946 KB, 6,230 rows | `https://phabidb.vm.uni-freiburg.de/static/covpdb/download/CovPDB_Covalent.tsv` |
| **PubChem** property table for a CID list | CSV | ~160 B per compound | `https://pubchem.ncbi.nlm.nih.gov/rest/pug/compound/cid/{CIDs}/property/Title,MolecularFormula,MonoisotopicMass/CSV` |
| **ChEMBL** by preferred name | JSON | KB | `https://www.ebi.ac.uk/chembl/api/data/molecule.json?pref_name__in=...` |
| **ChEMBL** full dump | gzipped TSV / SDF | 279 MB / 888 MB | `https://ftp.ebi.ac.uk/pub/databases/chembl/ChEMBLdb/latest/` |
| **Broad Repurposing Hub** | TSV (9 `!` comment lines before the header) | 3.5 MB, ~13k drugs | `https://storage.googleapis.com/cdot-general-storage/repurposing_samples_20240610.txt` |
| **ZINC** 2D tranches | `.smi` | 128 KB per tranche | `https://files.docking.org/2D/{XX}/{XXYY}.smi` |
| **OTAVA** fragment libraries | SDF inside a ZIP | 103 KB–2 MB | `https://otavachemicals.com/sdf` |

Enamine, Life Chemicals and ChemDiv advertise direct SDF links for their
covalent libraries, but all three bounce to a login — free registration, no
scripted download.

---

## 5. Quick reference: what to use when

| You have | You want | Do this |
|---|---|---|
| A vendor library | It in a campaign | Ask for SDF or XLSX; import under **Library → Import** |
| A list of compound names | Masses and formulae | Resolve names to CIDs one at a time at PubChem, then one CSV call by CID |
| A UniProt accession | Candidate sites | Paste the FASTA into **Add target** |
| A UniProt accession | A structure | AlphaFold API → `pdbUrl` |
| A PDB ID | A structure | `files.rcsb.org/download/{ID}.pdb`, or `.cif` for large entries |
| An instrument file KiwiMS refuses | It read | `msconvert --mzML --64 --zlib` |
| A campaign to back up | A safe copy | Close the campaign first, then copy the `.kiwicamp`; see the manual on the `-wal` and `-shm` sidecars |
