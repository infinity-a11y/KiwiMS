# The KiwiMS campaign module

A manual for running a covalent-inhibitor screening campaign.


A campaign is one file that holds a screen: the protein targets, the
compound library, the plates you planned, and every experiment you
registered against it. The point of keeping them together is that
kinact/KI values only mean something next to each other when they came
from the same protein, the same library and the same analysis settings.

Every statement here was written against the source. Where the software
does something surprising, this manual says so rather than smoothing it
over, and chapter 8 lists what it does not do at all.

## Contents

1. [Getting started](#1-getting-started)
2. [Targets and structure](#2-targets-and-structure)
3. [The compound library](#3-the-compound-library)
4. [Plate planning and bench sheets](#4-plate-planning-and-bench-sheets)
5. [Experiments and results](#5-experiments-and-results)
6. [Settings and profiles](#6-settings-and-profiles)
7. [Reference and troubleshooting](#7-reference-and-troubleshooting)
8. [Known gaps](#8-known-gaps)

Each tab in the module also has a **?** button in the top right of its
card, which opens the same material for that one screen.

Source files are named without line numbers throughout. Line numbers go
stale on the next commit, and a wrong one sends you somewhere real and
unrelated, which is worse than sending you nowhere.


---

## 1. Getting started

A screening campaign in KiwiMS is a single file on your disk. It holds the target you are screening against, the compounds you are screening, the plates you plan to run, and every deconvolution run you register against it — so that the compounds in it can be ranked against one another rather than read plate by plate. This chapter covers the Campaign sidebar: creating a campaign, opening one, what the file actually is, and how the six areas of the module are laid out.

### What a campaign is

Before campaigns, KiwiMS analysed one plate at a time and kept nothing afterwards: once the session closed, the kinetics were gone and only the exported spreadsheet remained. A screening campaign is dozens of such plates against one target, and the question it exists to answer — which compound is the best binder, and how confident are we — can only be asked across all of them.

So a campaign is a file you own, not state the application owns. Everything KiwiMS knows about it lives in that one file: the target and its candidate modification sites, the compound libraries, the plate layouts, each registered experiment with its checksums, the per-compound kinetic fits, and an append-only history of what was done to it and when. You can copy it to a USB stick, open it on another machine, or archive it with the project, and it is complete.

The application states this itself. Hover the information button beside the word **File** at the top of the sidebar (its accessible label is `What a campaign is`) and you get:

> A campaign is one file holding its target, compounds, plates and every experiment registered against it.

One consequence is worth understanding from the start: the whole Campaign tab is inert until a campaign is open, because every action in it writes to that file.

### Opening the tab, and what you see with nothing open

The module lives on the **Campaign** tab of the KiwiMS navigation bar, between **Conversion** and **Logs**.

With no campaign open, the main panel shows a placeholder:

> **No campaign open**
>
> A screening campaign collects the plates run against one target, so their compounds can be ranked against each other.
>
> *Create a new campaign or open an existing one from the sidebar.*

The sidebar at this point shows only the **File** heading, the three file buttons, and a small state block reading `No campaign open`. The navigation list of areas is not drawn at all — it appears only once a campaign is open, and disappears again when you close one. There is nothing hidden behind a disabled control to go hunting for.

### The three File actions

The three buttons under **File** are icons only, with their labels on hover. Three labelled buttons stacked took up a third of the sidebar, and the icons here are the universal three. In left-to-right order:

| Icon | Hover label | What it does |
|---|---|---|
| plus | `New campaign` | Opens the **New screening campaign** dialog (next section). |
| open folder | `Open campaign` | Opens a Windows file dialog titled `Open a KiwiMS campaign`, filtered to `KiwiMS campaign (*.kiwicamp)`. |
| cross | `Close campaign` | Closes the open campaign. No prompt, no save step. |

**Opening.** The dialog is a genuine Windows file dialog, run in its own process so the rest of the session stays responsive while it is up. It is restricted to files — you cannot pick a folder here. The chosen file is validated before anything else touches it: KiwiMS checks it is SQLite and that it contains the `campaign`, `meta` and `experiment` tables. If it is not a campaign you get one sentence in a red toast — `This is not a KiwiMS campaign file: <filename>` — rather than a driver stack trace. Picking a per-run deconvolution `.db` by mistake is caught here.

On success a green toast reads `Opened <campaign name>`, and the line `Campaign opened: <name>` goes to the session log.

If the dialog itself cannot be started (not Windows, or the dialog helper is missing from the installation), you get the error toast `Could not open the file dialog.` instead.

**Closing.** Closing is immediate and safe. Every action in the Campaign tab commits to the file as it happens, inside a transaction, so there is no unsaved work to lose and nothing to confirm. Closing simply forgets the path: the navigation disappears, the main panel returns to the placeholder, and `Campaign closed` is written to the log. The file is untouched.

One small convenience: the area you were last in is remembered. Close a campaign, reopen it, and the sidebar selects the same area rather than returning you to Overview.

### Creating a campaign: the New screening campaign dialog

Click the plus button (`New campaign`). The dialog is titled **New screening campaign** and cannot be dismissed by clicking outside it.

| Field | Required | Notes |
|---|---|---|
| `Campaign name` | yes | Placeholder: `RACA covalent fragment screen`. This becomes both the campaign's name and, after sanitising, the file name. |
| `Objective (optional)` | no | Free text. Placeholder: `What this campaign is meant to establish, e.g. identify covalent binders of RACA Cys253.` Shown under the name in the sidebar whenever the campaign is open. |
| `Choose folder` | yes | Opens a second Windows dialog titled `Where should the campaign file go?`. Until you pick one, the line beside the button reads `No folder chosen yet.`; afterwards it shows the full path the file will be written to, name and extension included. |
| `Peak tolerance [Da]` | prefilled | Minimum 0.1, step 0.1. Seeded from your current saved settings (default 3). |
| `Max. stoichiometry` | prefilled | Integer, 1 to 20. Seeded from your settings (default 4). |
| `Preferred assignment` | prefilled | One of `Lowest stoichiometry`, `Closest mass`, `Declared shift order`. Seeded from your settings (default `Lowest stoichiometry`). |
| `Apply these settings whenever this campaign is opened` | checkbox, off | See below. |

Finish with **Create**, or abandon with **Cancel**.

**Why those three settings, and why here.** Every experiment in a campaign is ranked against every other one, so they must have been analysed the same way. A peak tolerance changed halfway through a campaign does not announce itself in the ranking — it just quietly moves compounds. These three are the parameters most likely to move a ranking, so they are settled once, at the point the campaign is created, rather than drifting run by run.

**What is actually recorded is more than those three.** On Create, KiwiMS takes a snapshot of *all* your saved settings — the deconvolution parameters, the conversion parameters and the kinetics thresholds alike — and stores it in the campaign, with the three values you typed in the dialog written over the top. The reasoning is that deconvolution parameters change the masses, conversion parameters change what is called a hit, and the kinetics thresholds change which constants are reported, so all three groups move a ranking and all three belong to the campaign. The dialog prompts for only three because a form asking for twenty-five parameters before a campaign exists is a form nobody fills in honestly.

**The auto-apply checkbox.** Leave it unticked and the campaign still records its settings; they simply sit there until you ask for them (Settings area, below). Tick it and those settings are applied to the session every time this campaign is opened. "Applied" means KiwiMS writes them as a settings profile of their own, named `Campaign: <campaign name>`, and makes that profile active — your own settings profile is not overwritten. The Conversion and Deconvolution sidebars rebuild on their own when this happens.

It is off by default, deliberately: opening a file is not by itself a request to change the parameters every other tab runs on, and a silent change there is the kind that costs a day to find.

### What happens when you click Create

In order:

1. The name is checked. Blank gives the warning toast `Give the campaign a name.`
2. The folder is checked. Not chosen, or no longer on disk, gives `Choose a folder for the campaign file.`
3. The file name is built from the name, sanitised (see the gotchas), with the `.kiwicamp` extension.
4. The SQLite file is created, the full schema written, and the single campaign row inserted with status `planning`, your Windows user name as `created_by`, a UTC creation timestamp and the KiwiMS build number.
5. The settings snapshot and the auto-apply flag are written, and the settings applied if you ticked the box.
6. The dialog closes, the campaign becomes the open one, `Campaign created: <name>` goes to the log, and a green toast reads `Created <name>`.

**It will not overwrite.** If a file already exists at that path, creation is refused with `A file already exists at: <path>` and nothing is written. A campaign is months of work and a file dialog makes it far too easy to land on an existing one. (This is also why creating a campaign asks for a folder plus a typed name rather than offering a save-as box.)

**A failure part-way through leaves nothing behind.** If the schema cannot be written, the half-made file is deleted again.

**Step 5 is deliberately allowed to fail quietly.** If the settings snapshot cannot be written, the campaign is still created and still usable; the failure is recorded in the session log as `Campaign settings not stored: ...` and there is no toast. A campaign without settings is usable; a half-created one is not. If you care about the recorded settings, check the Settings area afterwards.

### The campaign file

A campaign file is a single SQLite database with the extension `.kiwicamp`. SQLite does not care about the extension, but you do: it keeps a campaign visually distinct from the per-run `.db` files the deconvolution writes, which otherwise look identical in a file dialog.

There is no fixed location. The file lives wherever you put it — a project folder, a network share, an external drive. KiwiMS keeps no library of campaigns and does not reopen the last one at start-up; you open it yourself, every session.

Units inside the file are canonical, not as-declared. A campaign spans experiments declared in different units (one plate in nM and minutes, the next in µM and seconds), and comparing them requires one scale. Every concentration is stored in M, every time in seconds, and every rate in the units that follow (kinact in 1/s, KI in M, kinact/KI in 1/(M·s)). The unit you declared is stored alongside, so views can show the numbers the way they were measured.

The file carries a format version, currently 1. A campaign written by a newer build of KiwiMS is refused outright rather than opened partially — `This campaign was created by a newer version of KiwiMS (campaign format N, this build reads 1). Please update KiwiMS to open it.` Opening it would silently ignore whatever this build did not know about, show you an incomplete campaign with no hint anything was missing, and then save that incomplete picture back on the first write.

A second KiwiMS window may read a campaign while another writes to it; connections wait up to five seconds for a lock rather than failing. Connections are opened and closed around each operation, so the file is not left locked while it sits open in the application and you can move or delete it when you are done.

### The campaign state block

Immediately under the three file buttons, the sidebar shows one of three states.

| State | What is shown |
|---|---|
| Nothing open | The line `No campaign open`. |
| Open | The campaign name, the objective if one was given, and the file name (not the full path). |
| File gone | The line `The campaign file is no longer there.` |

The third state exists because a campaign file can disappear while it is open — a network share dropping, somebody tidying a folder. KiwiMS says so in one line rather than letting every panel error in turn.

Be aware of what the third state looks like in practice: the sidebar reports the file is gone, and the main panel falls back to the `No campaign open` placeholder, but the navigation list stays on screen because KiwiMS still has a path. Clicking the areas will not bring the panels back. Restore or re-open the file.

### The six areas

Once a campaign is open, the sidebar shows a list of six areas below the state block. The order follows the order a campaign is actually built in.

| Area | What it is for |
|---|---|
| `Overview` | Counts and progress for the whole campaign, plus its history. First in the list because it is what someone returning to a campaign after a week wants to see. |
| `Target` | The protein or proteins being screened, their uploaded structure, and the candidate modification sites on them. Set up once. |
| `Library` | The compounds. Set up once, extended as libraries arrive. |
| `Plan` | Turning target and library into plate layouts, before any data exists. |
| `Results` | Where the campaign is read: ranking, potency, coverage, and the registry of experiments. This is the area that exists for other people. |
| `Settings` | The analysis settings the campaign carries, beside the session's. |

Selecting an area changes the main panel to a card with its own strip of tabs. The split is on purpose: as a single tabset the campaign was a strip of tabs over a column two screens tall. Area in the sidebar, sections as tabs in the card, and each screen holds one thing.

The sections within each area are:

| Area | Tabs |
|---|---|
| Overview | `Summary`, `History` |
| Target | `Targets`, `Structure`, `Sites` |
| Library | `Compounds`, `Add`, `Import` |
| Plan | `Design`, `Layout`, `Plates` |
| Results | `Ranking`, `Potency`, `Coverage`, `Experiments` |
| Settings | `Analysis` |

Every one of these is empty-safe. A campaign is created with nothing in it and all six areas are reachable immediately; each panel says what is missing and how to add it rather than erroring or showing a blank card.

Switching areas does not re-read the campaign from disk unnecessarily, and writing to the campaign does not rebuild the navigation under your cursor — the area list is drawn from the open file path, not from the write counter.

### The help button in each card

At the right-hand end of every card's tab strip there is a question-mark button, labelled `Help` on hover. It opens a help page for the section that is currently open — not a single manual for the whole module. Moving to another tab changes which page the button opens.

The explanations that would otherwise sit as paragraphs above each table live behind this button, which is most of the vertical space the layout gives back.

All sixteen area-and-tab combinations listed above have a help page. The button is drawn only when a page exists for the open combination, so a help button that opens nothing cannot occur.

The help pages are self-contained: formulas in them are plain HTML, not MathJax, because MathJax loads from the internet and KiwiMS runs on lab PCs that are often offline. Nothing in these pages needs a network connection.

### Changing the recorded settings later

You are not stuck with the three values you typed at creation. Go to **Settings** → `Analysis`. The toolbar there has:

| Control | Effect |
|---|---|
| `Apply to session` | Makes the campaign's recorded settings the active ones, as the profile `Campaign: <name>`. |
| `Take from session` | Overwrites the campaign's record with your current saved settings. |
| `Apply when opened` | The same auto-apply flag as the checkbox in the New-campaign dialog, editable at any time. |

Below the toolbar is a table of the settings that **differ** between the campaign and your saved session settings — only the differences, because a table of twenty-five rows that agree hides the two that do not. The line above it tells you which case you are in: `This campaign carries no settings yet. Take them from the session to record the ones it is ranked under.`, or `The session's saved settings match this campaign.`, or `N setting(s) differ from the session's saved settings. Experiments registered now are analysed under the session's.`

Note the last of those carefully. The campaign recording a value does not by itself make an experiment use it. What the next run uses is the session's settings; the campaign's record is what you compare against.

### What the campaign file holds

Everything below lives in the one `.kiwicamp` file. You will never need to open it in a database tool to use KiwiMS, but knowing what is in there tells you what travels with the file, and what you would lose if you kept only an exported spreadsheet.

| Table | What it holds |
|---|---|
| `meta` | A small key-value shelf: the file's format version, the build that created it, the settings snapshot and the auto-apply flag. New kinds of information go here rather than into new tables, because adding a table would bump the format version and make campaigns written here unopenable on an older install, whereas an unfamiliar key is simply ignored. |
| `campaign` | Exactly one row — the file *is* the campaign. Name, description, objective, status, who created it, when, with which KiwiMS build, and when it was last modified. |
| `target` | The proteins. Name, role (primary or otherwise), UniProt accession, gene, organism, sequence and its length, average and monoisotopic masses, the masses you declared, a PDB identifier, and the uploaded structure file itself stored as bytes. More than one target is allowed because selectivity counter-screens — the same compounds against an off-target protein — are part of a campaign. |
| `target_residue` | Candidate covalent modification sites on each target: chain, position, amino acid, whether it is the selected site, and a score with the method and rationale behind it. |
| `compound_library` | One row per library you imported: its name, vendor, catalogue, version, the source file it came from and that file's checksum, and when it was imported. |
| `compound` | One row per compound: name, catalogue ID, SMILES, InChIKey, formula, average and monoisotopic mass, warhead, the adduct formula and the monoisotopic mass the protein gains on modification, plate barcode and well, stock concentration, purity, lot and notes. The mass shift is the column the rest of KiwiMS actually needs — it is the number you used to type into the experiment configuration by hand. |
| `instrument` | Instruments, by name. You never maintain this directly: typing an instrument name when registering an experiment creates the row if it is new, so the names accumulate and can be grouped on later. |
| `plate` | A plate: barcode, label, format (96 by default), purpose, which target it is against, status (planned by default), planned date. A campaign is planned in plates before any data exists, which is what makes the progress view possible. |
| `plate_well` | One row per well of a planned plate: its role (sample, control, …), which compound and target are in it, the concentration and incubation time both as you declared them and in canonical units, replicate, and sample name. |
| `experiment` | One registered KiwiMS run: name, purpose, run date, operator, instrument, method, buffer, temperature, the path and SHA-256 checksum of the deconvolution database and of the configuration used, the KiwiMS build, the analysis settings it ran under, sample and hit counts, and when it was registered. The checksums are the point — they say which bytes produced these numbers, so a result can be traced back even after both files have been moved. A deconvolution database that has since been re-run under different parameters has a different checksum, which is the only reliable way to notice that two registered experiments are not what they claim to be. |
| `experiment_sample` | The configuration rows as the experiment actually ran them: sample, replicate, well, protein, compounds, concentration and incubation in both declared and canonical units, and whether the sample was included. |
| `result_binding` | One measured binding point: percentage binding for a sample against a protein–compound complex, with concentration, incubation time and stoichiometry. |
| `result_kinetics` | The headline result: one row per experiment × protein × compound. kinact and its standard error, KI and its standard error, the kinact/KI ratio with standard error and confidence interval, maximum binding, the model, how many concentrations and points went into it, whether the fit succeeded, and any warnings. |
| `result_kobs` | The per-concentration k_obs values behind each fit, with their standard errors and plateaus, so the campaign can redraw binding curves without reopening the original run. |
| `event_log` | Append-only history: timestamp, who, what action, on what. Nobody is being audited here — it is the cheapest possible answer to "why do these two numbers differ". This is what the Overview → `History` tab shows. |

Two deliberate redundancies are worth knowing about, because they show up if you ever read the file directly.

First, result rows carry the protein and compound as the plain text the experiment declared, not only a link to the compound in the library. An experiment may be registered before its compounds have been imported, or may name a compound the library never had; losing the result because the link does not resolve would be worse than storing the name twice. The link is filled in when it can be resolved and left empty when it cannot.

Second, the canonical value and the declared unit sit side by side, so nothing has to re-derive one from the other on the way out.

### Things that catch people out

- The campaign name and the file name are not the same thing. Characters Windows refuses in a file name (< > : " / \ | ? *) are replaced with a hyphen, runs of whitespace are collapsed, and the result is truncated to 120 characters (campaign_sidebar.R). "RACA: fragment set 3/4" is stored as the campaign name but lands on disk as RACA- fragment set 3-4.kiwicamp. Check the path preview under Choose folder before clicking Create.
- KiwiMS does not remember your campaign between sessions. There is no recent-files list and nothing in the session-restore logic refers to campaigns; you open the file by hand each time you start the application.
- The New-campaign dialog records a snapshot of ALL your saved settings, not just the three it asks about. The three prompted values are written over that snapshot. If your deconvolution or kinetics settings are not what you want the campaign ranked under, fix them before creating the campaign — or use Settings > Analysis > Take from session afterwards.
- If storing the settings fails during creation, the campaign is still created and there is no toast about it — only a line in the session log (campaign_sidebar.R). The campaign then carries no settings, which Settings > Analysis will tell you.
- Ticking the auto-apply box changes your active settings profile every time the campaign is opened. The new active profile is named 'Campaign: <name>' and the Conversion and Deconvolution sidebars rebuild to match. Your own profile is not overwritten, but it is no longer the active one.
- The campaign recording a setting does not make the next run use it. Experiments are analysed under the session's settings; the campaign's copy is the reference you compare against. The Settings > Analysis note says so explicitly when the two differ.
- Settings comparisons are against your SAVED settings. A value typed into the Conversion sidebar but not saved is what the next run actually uses, and will not appear in the difference table (help_pages.R).
- When the campaign file disappears while open, the sidebar says so but the area navigation stays on screen and the main panel shows the 'No campaign open' placeholder. Clicking an area will not bring the panels back.
- Create refuses to overwrite. If you intend to replace a campaign you must delete or rename the old file outside KiwiMS first.
- A campaign file written by a newer build of KiwiMS cannot be opened at all. It is refused, not partially read.
- Closing a campaign needs no confirmation because there is nothing unsaved — every action commits to the file as it happens, inside a transaction.


---

## 2. Targets and structure

A campaign is defined by what it screens against, so the Target area is the first thing to fill in after creating the campaign file. It holds four tabs: Targets (the proteins themselves, added through a modal dialogue), Structure (a three-dimensional view of any uploaded coordinate file), Ligandability (the cysteines of that structure, ranked) and Sites (every residue in the declared sequence that a covalent warhead could reach). Everything you enter here is written into the campaign file itself — including the structure, as bytes rather than as a path — so the campaign still draws its protein after it is copied to another machine.

### Finding the Target area

Open a campaign, then choose **Target** in the sidebar's area list. The sidebar picks the area; the tabs inside the card pick the section. The Target area has three:

| Tab | What it shows |
|---|---|
| **Targets** | The **Add target** button, one detail card per target, and a table of all targets |
| **Structure** | Four viewer controls and the NGL structure viewer |
| **Sites** | One row per candidate modification residue, across all targets |

The question-mark button at the right-hand end of the tab strip opens a short help page for whichever tab is open. It appears only for tabs that have one; all three Target tabs do.

A campaign may hold more than one target. That is deliberate: a counter-screen — the same compounds run against a protein they should not hit — is how selectivity is established, and it belongs in the same campaign file as the primary target.

### Adding a target

On the **Targets** tab, click **Add target**. A dialogue titled **Add a target** opens. Only the first field is required.

| Field | Required | Notes |
|---|---|---|
| **Name** | Yes | Free text, placeholder `RACA`. Must be unique within the campaign. This is the name shown everywhere else — in the structure viewer's target list, on plate sheets, in the event log. |
| **Role** | Yes (defaults) | Drop-down with **Primary target** and **Counter-screen**. Stored as `primary` / `counterscreen` and shown raw in the Role column. |
| **UniProt (optional)** | No | Free text. Recorded and displayed; nothing is fetched from it. KiwiMS never goes to the network. |
| **Gene (optional)** | No | Free text. Appears in the Targets table, not on the detail card. |
| **Measured mass(es)** | No | Free text, placeholder `50122 or 50000/50122`. See below. |
| **Sequence (FASTA or plain, optional)** | No | Paste a FASTA record or a bare sequence. |
| **Structure (PDB or mmCIF, optional)** | No | File chooser; see *Attaching a structure file*. |

Click **Add** to save, **Cancel** to abandon. Two things can stop the save:

- **"Give the target a name."** — the Name field is blank or whitespace.
- **"A target called 'X' is already in this campaign."** — target names are unique. There is no overwrite; pick a different name.

If you attached a structure, it is read and checked *before* the target is written, so a wrong file is refused while the dialogue is still open rather than leaving you with a target that cannot be drawn.

### The two-mass syntax

**Measured mass(es)** takes either one number (`50122`) or two separated by a forward slash (`50000/50122`) — typically the apo construct and the form you actually observe. The field is free text and is stored verbatim; it is shown as **Declared mass** on the detail card and in the Targets table, and printed on plate sheets as `Declared mass [Da]`.

Only one piece of code interprets the slash: the sanity check on the detail card. It splits the entry on `/`, keeps the values that parse as numbers, and compares the *closest* one with the mass computed from the sequence. So `50000/50122` means "either of these is a mass I expect to see", and the check passes if the sequence mass is near either. Nothing else in KiwiMS parses this field — in particular it is not used to match measured masses in the Results area.

### The mass sanity check

When a target has both a sequence and a declared mass, and the two differ by more than 2000 Da, the detail card shows:

> The declared mass differs from the bare sequence by *N* Da. Modifications, tags or a cleaved signal peptide explain some of that; a gap this size is worth checking.

The computed mass is the bare chain only — no disulfides, no signal-peptide cleavage, no glycans, no tags — which is precisely why KiwiMS asks you for the measured mass instead of calculating one. The check exists to catch a transposed digit or the wrong construct, not to replace your measurement. Below 2 kDa nothing is said, because that much is ordinary chemistry.

### What a sequence buys you

The sequence field accepts a pasted FASTA record or plain residue letters. If the text begins with `>`, that line is taken as the header and discarded from the sequence; everything up to the next `>` is the sequence. **Only the first record is read.** A multi-record file is far more likely to be the wrong file than a request to merge, so the rest is dropped silently. Anything that is not a letter — digits, spaces, line breaks — is stripped, so copying a numbered sequence out of a viewer works without cleaning it up first.

Giving a sequence turns on four things:

| What appears | Where |
|---|---|
| **Residues** — the chain length | Targets table and detail card |
| **Cysteines** — the count of C in the sequence | Detail card |
| **Sequence mass** — the bare chain mass, to 0.1 Da | Detail card |
| The candidate site list | **Sites** tab |

The site list is written once, when the target is added. Every cysteine, lysine, serine, tyrosine, threonine and histidine in the sequence gets a row. Cysteine is listed first and foremost because it is what essentially every covalent campaign targets, but warheads exist for the other five and a campaign that changes warhead class should not have to re-import its target.

The mass shown is the average mass of the bare chain plus water. If the sequence contains any letter outside the twenty standard residues plus U (selenocysteine) and O (pyrrolysine) — an `X`, `B` or `Z` from a draft or a consensus — no mass can be computed, **Sequence mass** shows an em dash, and the declared-mass check is skipped. The residue counts and the site list are unaffected.

Without a sequence the target is still perfectly usable: it can be named on plates and printed on sheets. It simply has no site list and no mass check.

### Attaching a structure file

The **Structure (PDB or mmCIF, optional)** chooser in the Add-a-target dialogue is the only way a structure enters a campaign. There is no fetch from RCSB, PDBe or AlphaFold, by design — KiwiMS is an offline desktop application, and the viewer is handed file *contents* rather than an accession code, because an accession is what would send it to the network.

Download the file yourself, then upload it.

### Accepted formats

| Extension | Format |
|---|---|
| `.pdb` | PDB, text |
| `.ent` | PDB, text (the RCSB `pdbXXXX.ent` naming) |
| `.cif` | mmCIF |
| `.mmcif` | mmCIF |
| `.mcif` | mmCIF |

Binary formats — `.mmtf`, `.bcif` — are deliberately absent. The viewer refuses them outright. Compressed files are refused too: `6oim.pdb.gz` has the extension `gz`, which is not on the list, so decompress before uploading.

**The size cap is 20 MB.** A structure is embedded in the page each time it is drawn, so an outsized upload is paid for on every view. 20 MB is far above any single protein.

### Errors a bad upload can produce

Each of these appears as a warning toast, with the dialogue still open, so you can pick a different file and click **Add** again.

| Message | What it means |
|---|---|
| "A structure file must be one of: .pdb, .ent, .cif, .mmcif, .mcif." | The file name's extension is not on the list. A `.gz`, `.bcif`, `.mmtf`, `.txt` or extension-less download lands here. |
| "That structure file is empty." | Zero bytes, or the size could not be read. Usually a failed download. |
| "That structure is N.N MB; the limit is 20 MB." | Over the cap. |
| "That file is binary, not a text structure file." | A NUL byte was found. The file is not the text format its name claims — a binary CIF or a compressed file renamed. |
| "No atom records in that file." | The text carries no coordinates: no `ATOM`/`HETATM` record for PDB and ENT, no `_atom_site` for CIF. This is the one that catches a sequence file, a spreadsheet or an HTML error page saved under a `.pdb` name — which is exactly what a blocked download gives you. |

The last check is deliberately lenient. Its job is to catch the *wrong file*, not to validate the format; validation is the viewer's job and it does it better. One thing it is strict about: a file whose entire content is the word `HETATM` is rejected, because a short string with no newline is read by the viewer as a PDB accession code and would send it to the network.

If a file passes all five checks but the viewer still cannot parse it, you get an error toast on the Structure tab reading **"That structure could not be drawn:"** followed by the viewer's own message. Without it you would get an empty black box and no explanation.

### The Structure tab

The tab shows a single viewer, 430 pixels tall on a near-black background, with four controls in a strip above it. If no target in the campaign has a structure the whole strip is hidden and you see instead:

> No structure in this campaign yet.
> *Attach a PDB or mmCIF file when you add a target. It is kept inside the campaign file, so it travels with it.*

**None of the four controls carries a caption.** Identify them by position and content, left to right:

| # | Control | Choices | Default |
|---|---|---|---|
| 1 | Target | Only targets that actually carry a structure, by name | first in the list |
| 2 | Representation | Cartoon, Surface, Ball and stick, Licorice, Spacefill, Ribbon, Backbone, Trace | Cartoon |
| 3 | Colouring | By chain, By secondary structure, By residue index, By element, By hydrophobicity, By B-factor | By chain |
| 4 | Residue highlight | Tick boxes, inline: Cysteine, Lysine, Serine, Tyrosine, Threonine, Histidine | Cysteine ticked |

NGL offers roughly two dozen representations; these eight are the ones that say something a covalent campaign cares about — the fold, the surface a compound has to approach, and the side chains a warhead has to reach.

Ticked residue classes are drawn as yellow ball-and-stick on top of the main representation. Untick everything and the highlight disappears; the main representation stays.

Changing representation, colouring or highlight updates the open viewer in place — the structure is not re-sent and **the camera is not reset**, so a view you have rotated and zoomed to survives a change of style. Changing the *target*, by contrast, loads a new structure and resets the view, as it must.

The target list is only rebuilt when the set of targets that carry a structure actually changes, not on every write to the campaign, again so that a rotation you have just made is not thrown away by an unrelated save elsewhere in the module.

### Why the highlight selects by residue name, never by position

This is the one behaviour in the Target area most likely to surprise you, so it is worth stating plainly: ticking **Cysteine** highlights *every cysteine in the structure*. It does not highlight the cysteine you care about, and there is no way to ask for one by number.

The reason is that the two numbering systems in play do not agree. The candidate site list numbers residues by where they fall in the sequence *you* supplied, counting from one. A structure numbers its residues however its author chose. A construct with a cleaved tag is offset by a constant; a structure with disordered loops is offset unevenly; a chimeric or truncated construct is offset arbitrarily. Asking the viewer for "residue 184" would therefore produce a confident highlight on whichever residue happens to sit at 184 in that particular file, which may be a different residue entirely — a wrong answer that looks like a right one.

Asking for "every cysteine" is a question about chemistry. Both the sequence and the structure answer it the same way, and it is the question a covalent campaign is actually asking.

The viewer carries the same restraint. Every residue of a ticked class is drawn alike, in the same colour, at the same prominence: the picture says what is chemically possible and nothing more. Ranking the cysteines among them is a separate, explicit act, on its own tab, with every measurement behind it shown — see [The Ligandability tab](#the-ligandability-tab).

### The Sites tab

One row per candidate modification residue, across every target in the campaign, fifteen rows to a page, sorted by target name then position.

| Column | Contents |
|---|---|
| **Target** | The target's name |
| **Residue** | One-letter code: C, K, S, Y, T or H |
| **Position** | Index along the sequence as supplied, counting from one |
| **Selected** | `yes` when the residue is flagged; blank otherwise |
| **Source** | `sequence` for a row written from the pasted sequence, `structure` once the Ligandability tab has scored it |
| **Score** | blank until a structure has been scored; see below |
| **Why** | the measurements behind the score, in words |

Positions are sequence positions, not a structure's author numbering — the same distinction as above, and the reason the viewer highlights by chemistry. The **Why** column is the one place both numbers appear together: it opens with the structure's own name for the residue, as in `Cys A/145`, so you can find it in the viewer.

The list itself is what is chemically *possible*, not what is reactive. Which of these residues a compound actually modifies is what the screen measures. The **Score** column is a ranking of the cysteines among them, and only ever that — it is written by [the Ligandability tab](#the-ligandability-tab), only when you press **Save to sites**, and it is blank until you do.

In the current build the **Selected** column is always blank: no part of the interface sets the flag. Clicking a row highlights it but does nothing else.

### The Ligandability tab

Which cysteine on this target is worth aiming a warhead at. The **Sites** tab lists every residue a warhead could in principle reach, which on a 300-residue protein is sixty or seventy rows and no help at all in choosing what to put on a plate. This tab ranks the cysteines among them, so a screen starts with four or five candidates.

It needs a structure. With none attached, the tab says so and offers nothing.

Three controls: a target drop-down, **Score cysteines**, and **Save to sites**. Scoring is on a button rather than on the drop-down because it reads every atom of the structure; a tab that recomputed whenever the selection moved would make you wait for an answer you were only passing through. A protease takes about a third of a second, a 21-chain complex about two.

| Column | What it is |
|---|---|
| **Chain** | the chain the cysteine is on |
| **In structure** | the residue number *the file* uses — what to type into a viewer |
| **Position** | the same residue counted along *your* sequence; the number the Sites tab uses |
| **SASA (A2)** | how much of the thiol sulfur a water can touch. A fully exposed one is about 128; zero means buried in this conformation |
| **Neighbours** | residues with a backbone carbon within 8 Å of the sulfur |
| **Basic** | how many of those are lysine, arginine or histidine — a basic neighbour lowers a thiol's pKa, which is what makes it nucleophilic enough to react |
| **Nearest ligand (A)** | distance to the closest heteroatom that is not water |
| **Disulfide** | `yes` when the sulfur is within 2.5 Å of another |
| **Score** | the model's output, as a rank |

**Nearest ligand is the column to read first.** Around 1.8 Å means something is already covalently bound to that cysteine, which is the strongest evidence a structure can offer — stronger than any model. On the four co-crystals this was checked against the figure came out at 1.79, 1.81, 1.84 and 1.85 Å, in every case on the cysteine the literature calls the site.

### What the score is, and what it is not

The score is CovCysPredictor, published by Reimer and colleagues in the *Journal of Chemical Information and Modeling* in 2025. It is a logistic regression over the exposed surface of the thiol and the residues around it. Its twenty-four coefficients are built into KiwiMS; nothing is fetched and nothing extra is installed.

One term of the published model is missing. It asks whether the cysteine falls inside a pocket, which needs software that has no Windows build. Leaving it out subtracts the same amount from every cysteine, so **the order they come in is unchanged**, but the published threshold between ligandable and not no longer means anything. Read the column as a rank. There is no cut-off, and the interface will not offer you one.

Two further limits are worth holding on to:

- **A structure is one conformation of one construct in one crystal.** A cysteine buried in it may be exposed in solution. A cysteine the model likes may be chemically inert for reasons no geometry shows. The screen is what settles it; this tab only decides what to screen.
- **The model has never seen a disulfide.** On lysozyme it ranks the most exposed half of a cystine first, and that sulfur is not free to react with anything. KiwiMS therefore filters disulfides out in front of the model rather than scoring them: all eight of 1LYZ's cysteines are caught, sorted to the bottom, and left unscored — with their measurements kept, so a disulfide-rich protein reads as disulfide-rich rather than as empty.

### How the two numbering systems are reconciled

**In structure** and **Position** are the same residue counted two ways, and reconciling them is what lets a score computed from a structure land on a row of the Sites table.

KiwiMS works the offset out by vote. Every residue the structure contains proposes one offset for each place its own letter appears in your sequence, and the offset the most residues agree on wins. A disordered loop costs the tally the residues it swallowed and nothing else; a point mutation costs one. No alignment library is involved, and none is installed.

Above the table, one line says how much of the structure your sequence explains. At 100% the file is the protein you declared. Below 90% it is not — a different isoform, a homologue, or simply the wrong accession — and the line says so in those words. Nothing is refused on that basis: deciding a file is wrong is your judgement, not a threshold's.

Worked examples, all real files:

- **6OIM** (KRAS G12C) against its own RCSB FASTA comes out at **−14**, which is exactly the length of the His-tag the FASTA carries and the structure does not.
- **4G5J** (the EGFR kinase domain, numbered by full-length EGFR) comes out at **692**, with all 307 observed residues agreeing despite the gaps.
- **6LU7** chain A against the *first* record of its own FASTA — which is the inhibitor peptide, not the protease — comes out at 0.98% agreement. That is the warning working.

### Saving

**Save to sites** writes each score onto the matching row of the Sites table, along with the measurements behind it and `structure` in the Source column. It is an annotation on the campaign's own list of candidate residues, not a second list beside it: nothing is inserted, and every residue the structure has nothing to say about keeps its blank score.

A cysteine the structure has and your sequence does not — an expression tag, a fusion partner, the wrong file — lands nowhere. The toast says how many sites were written, so a number lower than the number of rows on screen is the signal that some did not match.

A homodimer offers the same residue once per chain; the campaign has one row for it, and the better-scoring copy is the one kept.

Scoring again overwrites. There is no history of previous scores.

### What the Target area does not do

Worth knowing before you type, because each of these means getting it right the first time:

- **A structure cannot be attached later.** The file chooser exists only in the Add-a-target dialogue. **Edit selected** reaches the text fields, not the structure. If you add a target and the structure arrives tomorrow, the only route is a second target under a different name.
- **Editing a target does not re-derive anything.** Changing the sequence on an existing target leaves the Sites list as it was: candidate residues are written once, when the target is added.
- **Nothing is fetched.** UniProt accession and gene name are recorded as text. Supplying `Q8NB16` does not retrieve the sequence; paste the sequence yourself.
- **Organism, PDB ID and notes** are columns in the campaign file but have no fields in the dialogue, so they stay empty.

The practical consequence: have the name, the sequence and the structure file in front of you before you open the dialogue.

### Things that catch people out

- The four controls on the Structure tab have no labels at all (every selectInput is passed NULL as its label, campaign_main.R). You identify them by position and by the content of the drop-down.
- The structure target drop-down and the Targets table are both sorted ORDER BY role, name (campaign_structure.R, campaign_main.R). Because the sort is alphabetical on the stored role word, 'counterscreen' sorts above 'primary' — so a counter-screen target appears first and is the viewer's default selection.
- The residue highlight is by residue NAME, never position: ticking Cysteine lights up every cysteine in the file. There is no way to ask for a single residue by number.
- A compressed download (.pdb.gz, .cif.gz) is rejected with the format message, because tools::file_ext sees 'gz'. Decompress first.
- A blocked or redirected download that saved an HTML error page under a .pdb name fails with 'No atom records in that file.' rather than anything about HTML — that message is the usual symptom of a bad download, not of a bad structure.
- If the sequence contains X, B, Z or any other non-standard letter, sequence_mass returns NA (campaign_import.R): the detail card shows an em dash for Sequence mass and the declared-mass check is silently skipped. Residue counts and the Sites list are unaffected.
- Only the first FASTA record is parsed. Pasting a multi-chain FASTA (an RCSB entry FASTA, for instance) silently keeps chain A only.
- The declared mass field is free text. The slash form is interpreted by exactly one piece of code — the >2 kDa sanity note — and nowhere else; it does not feed mass matching in Results.
- The Sites table's 'Selected' column is always blank: no code path sets target_residue.selected to 1. Score, score method and rationale are written only by Save to sites on the Ligandability tab, and only for cysteines.
- Rows in both the Targets table and the Sites table are clickable (selection = 'single' in plain_table, campaign_main.R) but no observer reads the selection, so clicking does nothing.
- Removing a target cascades to its candidate residues and leaves any plate or result that referenced it pointing at nothing rather than deleting it. The confirmation dialogue says what will go.
- Scoring cysteines never writes anything on its own. The table on screen is discarded when you change target or close the campaign; only Save to sites makes it part of the campaign.
- add_target never writes target.mass_avg or target.mass_monoiso (campaign_import.R), but campaign_sheet.R prints target$mass_monoiso as 'Sequence mass [Da]'. That column on a plate sheet is therefore always blank, even when the detail card shows a sequence mass.


---

## 3. The compound library

The Library area is where the compounds you are screening enter the campaign. It has four tabs: **Compounds**, the list of everything declared in this campaign; **Structure**, a drawing of whichever compound came with coordinates; **Add**, for typing or pasting a handful of names; and **Import**, for a vendor file. Whatever route you take, KiwiMS ends up computing one number per compound — `delta_mass_monoiso`, the mass the protein gains when that compound binds — and that number, not the compound's molecular weight, is what the rest of the workflow is looking for in a spectrum.

### Getting there

Open a campaign, then choose **Library** in the sidebar's area list (`campaign_sidebar.R`). The main panel shows one card with four tabs:

| Tab | What it is for |
|---|---|
| **Compounds** | Every compound in the campaign, across all libraries, with buttons to edit or remove |
| **Structure** | A 3D drawing of the selected compound, where the file it came from carried one |
| **Add** | A text box for typing or pasting compound names, one per line |
| **Import** | A file picker for a vendor library file, with a preview before anything is written |

Each tab carries a question-mark **Help** button at the right-hand end of the tab strip, which opens the in-app help page for that tab.

### Import: the file formats KiwiMS reads

On the **Import** tab, click **Browse...** and choose your file. The format is taken from the file extension, not sniffed from the contents.

| Extension | How it is read |
|---|---|
| `.xlsx`, `.xls`, `.xlsm` | Via `readxl`. The **first worksheet only**; the first row is the header |
| `.sdf`, `.sd`, `.mol` | The SDF reader (see below): title line and data fields only |
| `.smi`, `.smiles` | One line per compound, `<SMILES><whitespace><name>` |
| anything else, including `.csv`, `.tsv`, `.txt` | Delimited text, with the delimiter detected from the header line |

The file picker offers `.sdf`, `.smi`, `.smiles`, `.csv`, `.tsv`, `.txt`, `.xlsx` and `.xls` (`campaign_main.R`). The reader also understands `.xlsm`, `.sd` and `.mol`, but the picker's filter does not advertise them.

**Delimiter detection.** For delimited text, KiwiMS counts commas, semicolons and tabs in the header line and takes whichever occurs most often. Nothing else is considered. This exists because Excel on a German-locale machine writes CSV with semicolons, which would otherwise arrive as one column per row; counting rather than merely looking for a semicolon means a comma-separated file containing one semicolon inside a compound name is still split on commas. If the header line contains none of the three, comma is assumed.

**Encoding.** The file is read as bytes and tested for valid UTF-8. If it is not valid UTF-8 it is treated as Latin-1 and converted, so a vendor sheet with an unlabelled Umlaut or a degree sign comes through rather than failing.

**Header detection.** Delimited text and Excel always treat the first row as a header — there is no headerless mode. The `.smi` reader is the exception: a header is only assumed when the first whitespace-separated token of line one is `smiles`, `structure` or `smi` (case, spaces, underscores and dots ignored). Blank lines and lines starting with `#` are dropped. Where a `.smi` line carries no name, the compound is called `cmp_1`, `cmp_2` and so on by line number, because a compound with no name cannot be keyed to anything later.

### How your column names are recognised

KiwiMS does not require particular column headings. It normalises each header by lowercasing it and deleting everything that is not a letter or digit — so `Catalog_ID`, `catalog id` and `CatalogID` are one and the same — and then matches it against a fixed list of synonyms. Name your columns using any spelling in the table below and the mapping will be right first time.

| Campaign field | Accepted headings (spaces, underscores, dots and case ignored) |
|---|---|
| `name` | name, compound name, compound, compound id, id, identifier, product name, mol name, molecule name, title, label |
| `catalogue_id` | catalogue id, catalog id, catalog number, catalogue number, cat no, cat, sku, product id, product number, vendor id, enamin id, id number |
| `smiles` | smiles, canonical smiles, isomeric smiles, structure, smi |
| `inchikey` | inchikey, inchi key, standard inchikey |
| `formula` | formula, molecular formula, mol formula, chemical formula, empirical formula |
| `mw_avg` | mw, molecular weight, mol weight, average mass, average mw, mw avg, formula weight, fw |
| `mw_monoiso` | monoisotopic mass, monoisotopic weight, exact mass, monoisotopic, mw monoiso |
| `warhead` | warhead, electrophile, warhead class, reactive group, electrophile class, chemotype, warhead type |
| `delta_mass_monoiso` | delta mass, mass shift, adduct mass, delta mass monoiso, modification mass |
| `plate_barcode` | plate barcode, plate, plate id, plate identifier, barcode, plate no, plate name |
| `well` | well, well position, well id, position, well no |
| `stock_conc` | stock concentration, stock conc, concentration, conc, stock mm |
| `stock_unit` | stock unit, concentration unit, conc unit, unit |
| `purity` | purity, purity percent, purity hplc |
| `lot` | lot, lot number, batch, batch number |

Matching is exact after normalisation — `Compound Name (vendor)` matches nothing, because the brackets and the extra word survive normalisation as part of the string.

Fields are filled in the order they appear in the table above, and a column, once claimed, is not offered to a later field. Within a field, the first synonym in the list that is present wins. That has one consequence worth knowing: `id` is a synonym for **name** and sits before `title`, so a file carrying both an `ID` column and an SDF title will use the ID as the compound's name and leave the catalogue number empty. If you want your readable names kept, head that column `Name` or `Compound Name`.

**Columns KiwiMS does not recognise are dropped.** A vendor sheet can carry forty columns of assay history; carrying them in would mean a database schema that changes with every supplier. Numeric fields (`mw_avg`, `mw_monoiso`, `stock_conc`, `purity`, `delta_mass_monoiso`) are converted with the full stop as the decimal separator; a semicolon-delimited sheet that writes `147,18` will silently give a missing weight.

### The SDF reader

Records are split on `$$$$`. From each record KiwiMS takes exactly two things:

- the **first line** of the record, stored as a field called `Title` (most vendors put the compound name there);
- every **data field**, that is a line beginning with `>` carrying `<FIELD_NAME>`, followed by one or more value lines and terminated by a blank line. Multi-line values are joined with a single space.

Records may carry different fields; the resulting table is the union of all field names, with `NA` where a record did not have one. Those field names then go through the same synonym mapping as any spreadsheet header, so `> <Molecular Formula>` lands in `formula` and `> <SMILES>` in `smiles`.

and, since this build:

- the **connection table** — the atom and bond block, up to the `M  END` line — kept verbatim. It is what the **Structure** tab draws. A compound imported from any other source has no coordinates and gets no drawing.

Note what the connection table is *not* used for: nothing derives a formula from it. That needs a valence model to place implicit hydrogens, which is a cheminformatics toolkit's job and not one KiwiMS ships. Every real SDF carries the formula as a data field anyway. If yours does not, add one before importing, or the compound will arrive with no mass and no mass shift.

Two things about PubChem's SDF in particular, since it is where most people get one:

- **Its title line is the CID, not the name.** Ibrutinib imports as `24821094`. Rename it under **Edit selected**, or import PubChem's property CSV instead, whose `Title` column is the chemist's name.
- **The 3D record carries no formula.** `?record_type=3d` returns conformer metadata and nothing else; the formula, molecular weight and exact mass are in the 2D record. For both a real conformer and a mass shift, import the 2D file for the numbers or supply the formula yourself.

A leading `PUBCHEM_` is stripped before a field name is matched, so `PUBCHEM_MOLECULAR_FORMULA` and `PUBCHEM_EXACT_MASS` land in `formula` and `mw_monoiso` with nothing renamed.

A file with no `$$$$` at all is treated as a single record.

### The preview, and the messages it shows

As soon as the file is chosen, KiwiMS reads it, maps the columns, computes what it can, and shows you the result. Nothing is written to the campaign at this point.

Above the table you get **"N compound(s) ready to import"**, then any problems found, then two fields and a button:

| Control | Default | Notes |
|---|---|---|
| **Library name** | the file name without its extension | Required. Must not already exist in this campaign |
| **Vendor (optional)** | empty | Stored with the library |
| **Import into campaign** | — | Writes the compounds |

The preview table shows eight columns — Name, Catalogue id, Formula, Warhead, Warhead source, Delta formula, Delta mass monoiso, Smiles. Read it as the proof that the mapping worked: if the Formula column is empty, your formula header was not recognised; if Name holds catalogue numbers, the `ID`-before-`Title` rule has bitten.

The messages you may see, and what each means:

| Message | Cause | Effect |
|---|---|---|
| `The file contains no rows.` | File read, nothing in it | Nothing to import |
| `N row(s) have no name or catalogue number and will be skipped.` | Blank name; catalogue number used as fallback where present | Those rows are dropped |
| `N duplicate compound name(s) will be skipped: ...` | Repeated names within the file, compared case-insensitively | Only the first is kept; up to five names are listed |
| `No usable compounds left after validation.` | Everything was dropped | Nothing to import |
| `N compound(s) have neither a formula nor a SMILES: their mass shift cannot be computed and has to be entered by hand.` | No structural information at all | They import, but with no mass and no mass shift |
| `N compound(s) have no recognised warhead: choose one to get a mass shift.` | SMILES present but no electrophile pattern matched, or no SMILES at all | They import, but with no mass shift |
| `Could not read the file: ...` | The reader threw — wrong format for the extension, corrupt file | Nothing is loaded |

On a successful import you get **"Imported N compound(s)"**, the preview clears, and a `library_imported` entry appears in the campaign's History.

Import refuses outright, with a message, if the library name is blank (`The library needs a name.`), if there is nothing to import (`There are no compounds to import.`), or if the name is taken (`A library called '...' is already in this campaign.`).

### Add: compounds typed or pasted in

Not every screen starts from a vendor plate. The **Add** tab takes a free-text list — a few compounds from a collaborator, or one more to follow up a hit.

The rules are:

- One compound per line. Blank lines are ignored.
- A name on its own is enough.
- A name followed by a **comma, semicolon or tab** and a molecular formula gives KiwiMS the formula as well. Only the first two fields of a line are read; anything after the second separator is discarded.

As shown in the placeholder:

```
BI-8925
MLN-4760, C12H15Cl2NO3
```

The comma/semicolon/tab equivalence is there so that two columns pasted straight out of a spreadsheet work without editing.

To the right of the box is a library-name field, pre-filled with **Added by hand**, and the **Add to campaign** button. Compounds entered by hand accumulate into that one library rather than making a new one per paste, because "the compounds I entered" is a single set. Change the name if you want a separate collection — for instance one per collaborator; the same name in two libraries is two separate compounds, because two collaborators' "A" need not be the same A.

Names already present in the target library are skipped rather than refused, so pasting a list that overlaps an earlier one adds what is new. The comparison is case-insensitive. If every name was already there you get the warning **"Those compounds are already in the campaign."** rather than a false success; an empty box gives **"Enter at least one compound name."** A successful add reports **"Added N compounds"** and clears the text box.

One important limitation of this route: a formula on the line yields the compound's monoisotopic and average **weights**, but **not a mass shift**. The mass shift needs a warhead class, the warhead class is guessed only from SMILES, and the paste format has no SMILES field. Use the Import route with a SMILES or a `warhead` column when you need the shift computed.

### The warhead field: what it is and how it is assigned

`warhead` names the electrophile class of the compound. Its only job is to say what leaves when the bond to the protein forms, because that determines the mass shift.

Each compound's warhead is set in one of two ways, recorded in `warhead_source`:

- **declared** — your file had a recognised `warhead` column (or any of its synonyms) with a value in it. A declared value is kept as it stands; it is never second-guessed from the structure.
- **inferred** — the field was empty, and KiwiMS matched a pattern against the compound's SMILES. The first class in the catalogue whose pattern matches wins, so the specific classes are tried before the general Michael acceptor, and fluorosulfate before sulfonyl fluoride (an `-O-SO2F` also contains an `SO2F`; both lose HF, so a mix-up there costs the label and not the mass).

If nothing matches, the warhead is left empty and no mass shift is produced.

The catalogue, with the neutral fragment each class expels and the residues it is listed as attacking:

| Key (what you write in a `warhead` column) | Shown as | Loses | Residues |
|---|---|---|---|
| `chloroacetamide` | Chloroacetamide | HCl | C |
| `bromoacetamide` | Bromoacetamide | HBr | C |
| `iodoacetamide` | Iodoacetamide | HI | C |
| `chloromethylketone` | Chloromethyl ketone | HCl | C, H |
| `fluorosulfate` | Fluorosulfate (SuFEx) | HF | Y, K |
| `sulfonyl_fluoride` | Sulfonyl fluoride | HF | Y, S, K, T, H |
| `nhs_ester` | NHS ester | C4H5NO3 | K |
| `cyanoacrylamide` | Cyanoacrylamide (reversible) | nothing | C |
| `vinyl_sulfone` | Vinyl sulfone | nothing | C |
| `epoxide` | Epoxide | nothing | C, D, E |
| `aziridine` | Aziridine | nothing | C |
| `beta_lactam` | Beta-lactam | nothing | S, K |
| `boronic_acid` | Boronic acid (reversible) | H2O | S, T, K |
| `nitrile` | Nitrile (reversible) | nothing | C, S |
| `aldehyde` | Aldehyde (reversible) | nothing | C, K |
| `acrylamide` | Acrylamide | nothing | C |
| `michael_acceptor` | Michael acceptor (other) | nothing | C |
| `other` | Other / addition | nothing | — |
| `none` | Non-covalent / unknown | — (no adduct at all) | — |

If you are supplying the column yourself, write the **key** exactly as spelled in the left-hand column — lower case, with underscores. The lookup is an exact string comparison; `Chloroacetamide` or `chloro-acetamide` matches nothing, and because the field is then not empty the SMILES guess is skipped too. The compound imports with that text sitting in its Warhead column and no mass shift at all, and no warning is raised. Use `other` for an electrophile that adds whole and is not in the list, and `none` for a non-covalent compound, which correctly gets no adduct.

The matcher is a set of regular expressions over the SMILES string, not substructure matching. It cannot see through ring closures or unusual atom orderings, so a warhead written in an odd order will be missed. That is an accepted limit: the alternative is shipping a full cheminformatics toolkit with the installer. Check the Warhead and Warhead source columns in the preview before you import.

### delta_mass_monoiso: the one number that matters

This is the column the rest of KiwiMS is built around, and it is worth being precise about what it is.

When a covalent inhibitor modifies a cysteine, the protein's measured intact mass goes up by the mass of what is actually attached to it — which is **not** the compound's molecular weight whenever the warhead expels a leaving group. `delta_mass_monoiso` is that gain: monoisotopic, neutral, for one bound molecule. `delta_mass_avg` is the same quantity on the average-mass scale, and `delta_formula` is the elemental composition of the attached fragment, printed in Hill notation so you can check it by eye.

The arithmetic:

| Chemistry | Rule | Worked example |
|---|---|---|
| Michael addition (acrylamide, vinyl sulfone, acrylate, cyanoacrylamide) — adds across a double bond, nothing leaves | Δ = M | Acrylamide C3H5NO, 71.0371 → **+71.0371** (propionamide adduct) |
| SN2 on a halo-acetamide — the thiolate displaces the halide, which leaves as HX | Δ = M − HX | Iodoacetamide C2H4INO, 184.9443 − HI 127.9123 → **+57.0215**, the carbamidomethyl delta everyone knows |
| Sulfonyl fluoride, fluorosulfate — loses HF | Δ = M − HF | Benzenesulfonyl fluoride C6H5FO2S → C6H4O2S |
| NHS ester acylating a lysine | Δ = M − C4H5NO3 (N-hydroxysuccinimide) | — |
| Boronic acid forming a boronate ester | Δ = M − H2O | — |
| Epoxide, aziridine, beta-lactam — ring-opening, nothing leaves | Δ = M | — |

Note that chloro-, bromo- and iodoacetamide all converge on the same adduct: the halogen is gone, so three compounds of quite different molecular weight produce the same +57.0215-type shift for the same acetamide core. That is exactly why the molecular weight is the wrong number to type into a configuration, and why KiwiMS computes this one for you.

**How it is derived.** KiwiMS parses the molecular formula into element counts, subtracts the element counts of the leaving group, and weighs what is left against monoisotopic and average atomic masses. Working in element counts rather than in masses is what makes `delta_formula` available, and the delta formula is what a reviewer actually checks.

The formula parser copes with what vendor formulas really look like:

- nested groups with multipliers, `CH3C(CH2)3CH3`;
- salts and hydrates in dot notation, `C6H5N.HCl` or `C6H5NO2.2H2O` — the components are **summed**, because the salt is what you weigh out. (`C6H5NO2.2H2O` parses as C6H9NO4.) The separator may be `.`, `·` or `*`;
- a leading stoichiometric coefficient on a component, as in the `2H2O` above;
- charge notation, which is stripped and ignored: `[C9H11N2O2]+` is treated as the neutral formula, because a protein adduct mass is a neutral mass difference.

The elements it knows are H, D, C, N, O, F, Na, Mg, Si, P, S, Cl, K, Ca, Fe, Co, Ni, Cu, Zn, As, Se, Br, I, B, Li and Pt. A formula containing anything else gives no mass — a platinum complex is fine, a ruthenium one is not.

**Two safety behaviours.** If a compound's formula cannot cover its own leaving group — an `H2O` labelled as a chloroacetamide, say — the delta is refused rather than computed, because subtracting would invent negative atoms and produce a number that is quietly wrong. And if the library gave only a molecular weight and no formula, the leaving group is subtracted numerically instead: you still get a correct `delta_mass_monoiso`, but `delta_formula` is empty. The `delta_source` column records which route was taken, `formula` or `weight`.

Weights behave differently from the delta. If your file supplies `mw_avg` or `mw_monoiso`, those values are kept and only the missing ones are filled from the formula. The delta columns are **always** recomputed and overwrite whatever was in the file — see the gotchas.

### The Compounds tab

Everything declared in the campaign, across every library, sorted by library then compound name:

| Column | Contents |
|---|---|
| Compound | `name` — this is the key that later matches results back to the library |
| Catalogue | `catalogue_id` |
| Library | the library this compound came in with |
| Formula | as supplied |
| Warhead | the catalogue **key**, e.g. `sulfonyl_fluoride`, not the pretty label |
| Adduct | `delta_formula` — the composition of what is attached to the protein |
| Mass shift [Da] | `delta_mass_monoiso`, rounded to four decimal places |
| SMILES | as supplied |

Three buttons sit above the table. **Edit selected** opens the one compound you have clicked for correction — name, catalogue number, formula, SMILES, warhead. Changing the warhead recomputes the mass shift; typing a mass shift by hand overrides it and records that you did. **Remove selected** takes one compound out, **Remove library** takes all of them, and both ask first.

### The Structure tab

A 3D drawing of the compound selected in the Compounds table, from the coordinates the file it came from supplied. The drop-down above it switches between ball-and-stick, licorice and spacefill.

Only compounds imported from an SDF or MOL file have coordinates, so only those appear in the picker. A compound added by name, or pasted as SMILES, gets no drawing — and that is on purpose. Generating a conformer needs a toolkit KiwiMS does not ship, and an invented shape shown next to a real protein structure reads as a binding pose. Nothing is better than something misleading.

The compound **name** is load-bearing beyond this screen. When you later register a completed analysis into the campaign, result rows are matched back to these compounds **by name**, compared case- and whitespace-insensitively (so `Cmp1 ` matches `cmp1`). A name that does not match still ranks — it just carries no structure, no warhead and no mass shift. Keep the names in your experiment configuration and the names in the library the same.

The mass shift is also printed on the plate work sheet, in the compound table of each plate's page, alongside the formula, MW, warhead and the source plate and well. That sheet is the bench copy: the number you need in the `Compound_1_Mass` … `Compound_5_Mass` columns of the experiment configuration is on it, so you are transcribing a computed value rather than working it out again at the keyboard.

### Correcting a bad import

A single bad row is fixed where it stands: click it, press **Edit selected**, correct it. That reaches the name, catalogue number, formula, SMILES, warhead and mass shift — which covers almost every import mistake worth fixing.

What it does not reach is a **column mapping** that went wrong across the whole file, because then every row is wrong and editing them one at a time is not a repair. For that, correct the file and import it again — removing the bad library first, if you do not want both in the campaign:

1. Fix the file — rename a column to a recognised synonym, add a `Formula` column, add a `warhead` column using the exact keys from the table above.
2. On **Import**, choose the corrected file.
3. Give it a **Library name** that is not already in use, or press **Remove library** on the bad one first to free the name.

Because of that, it is worth spending a moment on the preview table before clicking **Import into campaign**, particularly on a library of any size. Confirm that Name holds what you want to call the compounds, that Formula is populated, and that Warhead and Delta mass monoiso are filled for the compounds you expect to be covalent.

### Things that catch people out

- A declared warhead value must be the exact catalogue key, lower case with underscores (`chloroacetamide`, `sulfonyl_fluoride`). `Chloroacetamide` matches nothing; the field is then not empty, so the SMILES guess is skipped as well, and the compound imports with no mass shift and NO warning — the "no recognised warhead" message only fires when the field is empty. Verified by running annotate_compounds() on a row with warhead = "Chloroacetamide": delta_mass_monoiso came back NA.
- A `Mass shift` / `delta mass` column in your file is mapped and then overwritten. annotate_compounds() assigns df$delta_mass_monoiso unconditionally at the end, so the vendor's value is replaced by the computed one — or by NA when nothing can be computed. Verified: a CSV declaring Mass shift 147.0 / 133.0 imported as 147.0684 / 133.0528, and a row with a mass shift but no formula or SMILES imported with the shift gone entirely. There is no UI to put it back.
- The Add tab's own placeholder says a formula after a comma gets you a mass shift. It does not: it gets you mw_monoiso and mw_avg. The shift needs a warhead class, which is only ever guessed from SMILES, and the paste format has no SMILES field. Verified by running annotate_compounds() on name + formula alone.
- In an SDF, a data field called `ID` beats the record title for the compound name, because `id` precedes `title` in the name synonym list. The title is then dropped entirely (no synonym list claims it) and catalogue_id stays empty. Verified on a test SDF: the compound imported as `Z999`, not `Frag-1`.
- A column mapping still cannot be corrected in the interface: the preview shows you the guess, but there is no editor for it. Rename the column in the file and import again. Individual rows, by contrast, are editable after import.
- Removing a library removes its compounds, and any plate well or result that pointed at one is left pointing at nothing rather than being deleted. The confirmation dialogue says how many compounds will go.
- Numeric columns are parsed with a full stop as the decimal separator. A German-locale semicolon CSV writing `147,18` gives a missing weight, silently (the as.numeric warning is suppressed). Harmless when a formula is present, because weights are then computed.
- Excel files: the first worksheet only. There is no sheet selector.
- The delimiter is sniffed from the header line only, among comma, semicolon and tab. A file whose header has none of the three is read as comma-separated.
- delta_mass_monoiso is not written into an experiment configuration automatically. Grep over app/ finds it only in the Compounds table and the printed plate work sheet; the operator still types it into Compound_N_Mass by hand, which is exactly what the campaign_chem.R header describes as the status quo.
- Compound names are the join key for results. register-time matching is by name, case- and whitespace-insensitive; a name that does not match a library compound still ranks but carries no structure or mass shift.
- A formula containing an element outside the 26 KiwiMS knows (H, D, C, N, O, F, Na, Mg, Si, P, S, Cl, K, Ca, Fe, Co, Ni, Cu, Zn, As, Se, Br, I, B, Li, Pt) yields no mass and therefore no mass shift. Verified: formula_mass("C6H5Ru") returns NA.
- The recorded source_file for an imported library is Shiny's temporary upload path, not the path you picked the file from (campaign_main.R passes input$library_file$datapath), so the sha256 is of the temp copy and the stored path will not survive the session.


---

## 4. Plate planning and bench sheets

A campaign is agreed in compounds but executed in plates, and the arithmetic between the two is where a screening day goes wrong. The Plan area takes the four numbers that define a screen — compounds, concentrations, time points, replicates — multiplies them out, adds the controls every plate has to carry, splits the result over as many plates as it takes, and writes those plates into the campaign file. From the saved plates it prints a bench sheet: the plate grid at plate size, with the compound and dose in every well, which is what you actually pipette from.

### Getting to the Plan area

Open a campaign first. With no campaign open the module shows "No campaign open" and nothing else; create or open one from the sidebar.

The sidebar picks the area, the tabs inside the card pick the section. Click **Plan** in the sidebar list (the areas are `Overview`, `Target`, `Library`, `Plan`, `Results`, `Settings`, in the order a campaign is worked through). The Plan card has three tabs:

| Tab | What it is for |
|---|---|
| **Design** | The four design numbers, the units, the plate format, and the running sample count. Nothing here is saved. |
| **Layout** | The proposed well-by-well layout, as a table. Still nothing saved. |
| **Plates** | The plates actually written into the campaign, and the printable bench sheet. |

A question-mark button sits at the right-hand end of the tab strip and opens a short help page for whichever tab is open.

Planning needs a library. If the campaign has no compounds the Design tab shows "No compounds to plan with." and "Import a library first, on the Library tab."

### Design: the controls

All seven controls are on the Design tab. Defaults are what you get on a freshly opened campaign.

| Control | Default | Accepts | Notes |
|---|---|---|---|
| **Compounds** | the first eight names in the library | multi-select, type to filter | The list is every compound in the campaign library, sorted by name. There is no "select all" button; to plan a 320-compound library you select 320 entries. |
| **Concentrations** | `100, 250, 500, 1000, 2000` | free text, comma- or semicolon-separated numbers | Values are sorted ascending and de-duplicated before use. Anything that is not a finite number is dropped without a message. |
| **Time points** | `10, 30, 60` | same | Same sorting, de-duplication and silent dropping. |
| **Concentration unit** | `nM` | `M`, `mM`, `μM`, `nM`, `pM` | Affects what is stored and printed, never the well count. |
| **Time unit** | `min` | `min`, `s` | As above. |
| **Replicates** | `2` | spinner, 1 to 8, step 1 | A fractional entry is truncated (2.7 gives 2 replicates). Clearing the box entirely breaks the plan — see the gotchas. |
| **Plate format** | `96-well` | `96-well`, `384-well` | No other format is offered, deliberately. |

Below them is the reminder "Concentrations and times are read as comma-separated lists." and the **Save plates to campaign** button.

The two unit selectors are worth a word, because they look as if they ought to change something and do not. The plan itself is deliberately unit-agnostic: 500 is 500 whichever unit is selected, and the plate count is identical. The units are carried along so that, when the plan is saved, each well is written twice — the number as you declared it, which is what goes on the bench sheet and into the pipette, and the same number in SI (molar and seconds), which is what lets a plate run in nM and minutes be compared with one run in micromolar and seconds. A plan saved with the wrong unit selected therefore stores a wrong SI value, and nothing downstream will question it.

Why the format list stops at 384: KiwiMS identifies a well as a letter and a number, and the experiment config reader accepts A1 to P24. A 1536-well plate needs two-letter rows, so it could be planned here but never read back from a run. Planning a layout the rest of the app cannot ingest would be worse than not offering it.

### What the summary tells you

As soon as at least one compound, one concentration and one time point are set, two sentences appear under the controls. With the defaults and eight compounds they read:

> 8 compounds x 5 concentrations x 3 time points x 2 replicates = 240 samples.
>
> With 4 control wells per plate, a 96-well plate holds 92 samples: 3 plate(s) needed.

The first line is the design multiplied out; the compound count is the number of *distinct* compounds selected. The second line divides that by the usable wells per plate.

| Format | Capacity | Control wells | Usable per plate |
|---|---|---|---|
| 96-well | 96 | 4 | 92 |
| 384-well | 384 | 4 | 380 |

Until a design is complete the panel reads "Choose compounds, concentrations and time points to see the plan."

Treat the plate count in the second line as a lower bound, not a promise. It is a plain division; the planner that builds the layout keeps each compound's series together and can therefore need more plates. The discrepancy is described below, and it matters because the toast you get on saving quotes this same number.

### The controls the planner inserts

Every plate is given four control wells. They are fixed — there is no UI anywhere in the Plan area to change their number, their roles or their labels.

| Role | Wells | Label written into the Replicate column | Why |
|---|---|---|---|
| `vehicle` | 2 | `DMSO vehicle 1`, `DMSO vehicle 2` | Gives the unmodified protein mass that binding percentage is measured against. A plate without one cannot be quantified at all, which is why it gets two. |
| `positive` | 1 | `Positive control` | Says the chemistry worked on a day when nothing else binds — the difference between "no hits" and "the assay failed". |
| `blank` | 1 | `Blank` | Background. |

The controls go on **every** plate, not once per campaign. A plate is the unit that shares an instrument run, a buffer batch and an operator's afternoon, so a vehicle well from yesterday's plate does not tell you whether today's worked.

### Well numbering and fill order

Wells are named row letter plus column number, A1 upwards: A–H × 1–12 for 96-well, A–P × 1–24 for 384-well.

They are filled **column-major** — A1, B1, C1, … H1, then A2 — because that is the direction a multichannel pipette moves and the order plate readers and autosamplers report in. Filling across the rows would lay a concentration series at right angles to the way you actually pipette.

The four controls take the first four wells, so on a 96-well plate:

| Well | Role | Contents |
|---|---|---|
| A1 | vehicle | DMSO vehicle 1 |
| B1 | vehicle | DMSO vehicle 2 |
| C1 | positive | Positive control |
| D1 | blank | Blank |
| E1 onwards | sample | the first compound's series |

Samples then follow in a fixed order: compound (in the order you selected them), then concentration ascending, then time ascending, then replicate R1, R2, …. For the default design the first sample wells of Plate 01 come out as:

| Well | Compound | Concentration | Incubation | Replicate |
|---|---|---|---|---|
| E1 | C1 | 100 | 10 | R1 |
| F1 | C1 | 100 | 10 | R2 |
| G1 | C1 | 100 | 30 | R1 |
| H1 | C1 | 100 | 30 | R2 |
| A2 | C1 | 100 | 60 | R1 |
| B2 | C1 | 100 | 60 | R2 |
| C2 | C1 | 250 | 10 | R1 |
| D2 | C1 | 250 | 10 | R2 |

Replicates of the same condition are therefore adjacent in the pipetting direction, and a compound's whole dose–time block is contiguous.

On a 384-well plate the layout is the same shape: controls in A1–D1, samples from E1, down the sixteen-row columns.

### How the plan is split across plates

Plates are filled one compound at a time, and a compound's samples are kept on a single plate wherever they fit. A concentration series split across two plates has a plate effect folded into its kinetics, and the kinact/KI fit has no way to see it.

The rule in full:

1. Take the compounds in selection order. Each carries a block of (concentrations × times × replicates) wells.
2. If the next block fits in what is left of the current plate, add it.
3. If it does not, close the current plate — leaving the remaining wells empty — and start a new one.
4. A block larger than a whole plate on its own cannot be kept together, so it is split: it fills the current plate first, then as many whole plates as it takes. (At 96-well with four controls, that is any compound needing more than 92 wells — for example 8 concentrations × 6 times × 2 replicates = 96.)

Plates are labelled `Plate 01`, `Plate 02`, … in that order, numbering restarting at 01 for every plan you save.

**The plate count in the summary can be too low.** The headline sentence divides samples by usable wells; the packing above can need an extra plate when a compound's block does not tile neatly. Worked example, confirmed by running the planner: three compounds at 5 concentrations × 5 time points × 2 replicates is 50 wells per compound, 150 samples. The summary says *2 plate(s) needed* — but only one 50-well block fits alongside another in 92 usable wells, so the layout comes out as three plates of 54 wells each (4 controls + 50 samples). The Layout tab shows the truth; so does the Plates tab after saving. The summary, and the toast quoted on saving, do not.

### The Layout tab

The Layout tab is the proposed plan, well by well, for every plate at once — twelve rows to a page. Nothing on this tab has been written to the campaign.

| Column | Meaning |
|---|---|
| **Plate** | `Plate 01`, `Plate 02`, … — the label the plate will be saved under. |
| **Well** | Row letter and column number, e.g. `E1`. |
| **Role** | `vehicle`, `positive`, `blank` or `sample`. |
| **Compound** | The library name. Empty on control rows. |
| **Concentration** | The bare number as typed, no unit. Empty on control rows. |
| **Incubation** | The bare time as typed, no unit. Empty on control rows. |
| **Replicate** | `R1`, `R2`, … on sample rows — and on control rows the control's label (`DMSO vehicle 1`, `Positive control`, `Blank`). The column does double duty, which is why a control row appears to have a replicate name. |

The table has paging but no search box, and there is no button to export it; the printed plate sheet is the only way the layout leaves the app. Use this tab to count the plates before you commit, and to check that a compound you care about has not been split across two of them.

### Saving the plan

**Save plates to campaign** writes the whole layout into the campaign file in one transaction. Per plate it writes a plate row — the label, the format, purpose `primary`, status `planned`, and a UTC creation timestamp — and one row per well holding the role, the compound name, the compound's library id, the concentration and incubation as declared with their units, the same two values converted to molar and seconds, and the replicate or control label.

Compound names are matched back to the library case-insensitively and ignoring surrounding spaces. The event is written to the campaign log as `plates_planned` with the plate ids and a count of plates and wells.

You then get a toast reading "Saved 3 plate(s)". That number comes from the headline summary, not from what was written, so on a plan that packs badly it can understate the plates now in the campaign. Check the Plates tab.

Three things the save does *not* do, each of which surprises people:

- **It does not attach a target.** The plate and its wells are saved with no target, even when the campaign has one. The bench sheet papers over this by printing the campaign's first target on every plate, which is right when a campaign has exactly one target and wrong when it has two.
- **It does not replace anything.** Press the button twice and you get a second, independent set of plates, labelled `Plate 01` upwards again. The Plates tab will then show two rows called `Plate 01`.
- **There is no way to delete a plate.** Nothing in the Plan area, or anywhere else in the module, removes a saved plate. Get the design right on the Layout tab before saving.

If you press Save with no plan on screen, nothing happens; the underlying error "There is nothing to save." only appears if an empty layout reaches the writer.

### The Plates tab

A list of the plates in the campaign, oldest first.

| Column | Meaning |
|---|---|
| **Plate** | The label, e.g. `Plate 02`. |
| **Format** | `96` or `384`. |
| **Purpose** | Always `primary` for plates made here — the planner has no purpose control. |
| **Status** | Always `planned`. No part of the app moves a plate to any other status, and registering an experiment does not link it to the plate it was run from. The Overview box "Plates planned" counts every plate for the same reason. |
| **Wells** | Total wells written for the plate, controls included (54 for the example above). |

This is the count to trust when you want to know how many plates a plan really produced.

Under the table sit the sheet controls. Before any plan is saved they read: "Save a plan above to get a plate sheet you can print and take to the bench."

### The printable plate sheet

Once plates exist, the Plates tab shows a multi-select listing every plate — all of them selected to begin with — and a **Plate sheet (print to PDF)** button.

Pick the plates you want and click the button. You get a single self-contained HTML file named after the campaign file, e.g. `RACA2_plate_sheet_20261224.html`. If you clear the selection entirely you get **every** plate, not none; clearing the box should not silently print nothing.

### What is on a page

One plate per page, A4 landscape, 10 mm margins, page breaks set so a plate is never split across two sheets. In order down the page:

| Block | Contents |
|---|---|
| Header | Plate label, campaign name; on the right the format (`96-well`), the purpose and the status. |
| Facts strip | `Target`, `Concentrations` (the distinct values with their unit), `Time points`, `Samples`, `Controls`, `Wells used`. |
| Write-on strip | Five ruled blanks: `Operator`, `Date`, `Instrument`, `Buffer / lot`, `Protein lot`. |
| The grid | The plate at plate size, row letters down the side, column numbers across the top. Each well shows the compound name in bold and the dose beneath it as, for example, `500 nM / 30 min`. Controls show their label. Wells with nothing planned in them are hatched. |
| Legend | The four role tints: `sample`, `vehicle`, `positive`, `blank`. |
| `Target` | Target, UniProt, Gene, Declared mass [Da], Sequence mass [Da], Residues. If the campaign has no target: "No target recorded for this campaign." |
| `Compounds on this plate` | Compound, Catalogue, Formula, MW [Da], Warhead, Δ mass [Da], Source plate / well — in the order the plate is pipetted, not library order. If none of the plate's compounds are in the library: "The compounds on this plate are not in the campaign library." |
| Footer | `KiwiMS campaign sheet ·` with the generation timestamp, the campaign name and the plate label. |

Roles are distinguished by a grey or pale-blue **tint** rather than a colour, because bench sheets get printed on whatever is in the machine, usually in greyscale, where a hue does not survive and a tint does.

### Printing it

At the top of the screen version, in text that does not print, is the instruction: "Print this page (Ctrl+P) and choose Save as PDF. One plate per page, landscape."

1. Open the downloaded `.html` file (double-click; it opens in your default browser).
2. Press **Ctrl+P**.
3. Choose your printer, or **Microsoft Print to PDF** / **Save as PDF** for a file.
4. Leave the orientation and margins alone — A4 landscape and the margins are already set in the document.

The file is one HTML document with its stylesheet inlined, so it works with no network: copy it to a USB stick, open it on the instrument PC, print it there. It is deliberately not a PDF — a real PDF of a table would need a LaTeX toolchain and hundreds of megabytes in the installer, and your browser already makes the PDF for free, on your paper size and your printer.

### Using it at the bench

Fill in the five blanks by hand before you start: operator, date, instrument, buffer lot, protein lot. These are the things the campaign database cannot know and that you will want three months later when a plate looks odd.

Pipette down the columns, the direction the grid is filled: controls into A1–D1, then samples from E1. The dose under each compound name is the final condition for that well, not a stock concentration — the stock you dilute from is in the compound table at the foot of the page, together with the source plate barcode and well the compound came from.

Keep the sheet. The footer carries the campaign name, the plate label and the moment the sheet was generated, which is enough to tie a scanned sheet back to the plate rows in the campaign file.

### Messages you may see

| Message | Where | What it means |
|---|---|---|
| "No compounds to plan with." / "Import a library first, on the Library tab." | Design | The campaign library is empty. |
| "Choose compounds, concentrations and time points to see the plan." | Design | One of the three lists is empty, so there is nothing to multiply out. |
| "Saved 3 plate(s)" | toast after saving | The plan was written. The number is the summary's estimate, not necessarily the number of plates created. |
| "Save a plan above to get a plate sheet you can print and take to the bench." | Plates | No plates in the campaign yet. |
| "There is nothing to save." | toast | An empty layout reached the writer. |
| "There are no plates to print." | toast | The sheet was asked for plates that are not in the campaign. |
| "The controls alone fill a 96-well plate." | toast | Only reachable if the control set is larger than the plate; not possible from the Plan area as shipped. |
| "Unsupported plate format: … (KiwiMS plans 96- and 384-well plates)." | toast | As above — the two formats in the dropdown are the only ones accepted. |
| A red error where the summary and Layout table should be | Design, Layout | Usually the Replicates box has been left empty. Type a number back in. |

### Things that catch people out

- The plate count in the Design summary, and the "Saved N plate(s)" toast, can be lower than the number of plates actually produced. The summary divides samples by usable wells; the planner keeps each compound's block together and may need an extra plate. Verified by running the planner: 3 compounds x 5 concentrations x 5 time points x 2 replicates (150 samples) reports "2 plate(s) needed" and lays out 3 plates of 54 wells. Count plates on the Layout or Plates tab, not in the summary.
- Clearing the Replicates box (rather than typing a number) makes the plan reactive fail with "argument must be coercible to non-negative integer" — the summary and Layout stop updating until a number is typed back in. Verified by calling plan_samples() with an empty replicate count.
- Pressing "Save plates to campaign" twice creates a second, independent set of plates labelled Plate 01 upwards again, and nothing in the app deletes a plate (no DELETE FROM plate or UPDATE plate exists anywhere under app/). Get the design right before saving.
- Saved plates carry no target: save_plates is called from the Plan area without a target_id. The bench sheet hides this by falling back to the campaign's FIRST target for every plate, which is wrong in a campaign with more than one target.
- A plate's Status is always 'planned'. Nothing in the app moves it on, and registering an experiment does not attach it to a plate (meta$plate_id is never supplied by the UI), so the Overview "Plates planned" box counts every plate forever.
- Clearing the plate selection on the Plates tab before downloading prints EVERY plate, not none — deliberate, so an emptied dropdown does not silently print nothing.
- Concentrations and time points are sorted ascending and de-duplicated, and entries that are not finite numbers are dropped with no warning. Typing "500, 100, 10o" gives you 100 and 500.
- The two unit selectors change nothing about the plan or the plate count, but they are what gets stored (both as declared and converted to molar/seconds). A plan saved with the wrong unit selected stores a wrong SI value silently.
- The Replicates spinner truncates a fractional entry: 2.7 plans 2 replicates.
- The Layout table has no search box and no export; the printed plate sheet is the only way the layout leaves the app.
- The bench sheet is an HTML file, not a PDF. You print it to PDF from the browser (Ctrl+P). This is deliberate: a real PDF renderer would add hundreds of megabytes to the installer.
- 1536-well plates are not offered on purpose — KiwiMS can only read wells A1 to P24 back from an experiment config, so a 1536 layout could be planned but never ingested.


---

## 5. Experiments and results

A campaign exists so that compounds measured on different plates, on different days, can be put in one order. This chapter covers the **Results** area: how a finished analysis is registered as an experiment, what is recorded alongside the numbers so that the ranking stays defensible months later, and how to read the four plots and the ranking table. It also sets out why the campaign ranks on kinact/KI and on nothing else, which is the single design decision that everything else in this area follows from.

### Opening the Results area

With a campaign open, the sidebar lists six areas: **Overview**, **Target**, **Library**, **Plan**, **Results**, **Settings** (`app/view/campaign_sidebar.R`). Choose **Results**. The card that appears has four tabs:

| Tab | What it holds |
|---|---|
| **Ranking** | One row per protein–compound pair, best estimate across all experiments |
| **Potency** | The ranking as a bar chart, and kinact plotted against KI |
| **Coverage** | What has been measured (heat map), and how well repeats agree |
| **Experiments** | Registration of a new run, and the list of registered ones |

The question-mark button at the right of the tab strip opens a short help page for whichever tab is open.

### How an experiment gets into a campaign

There is no import. An experiment is **the analysis currently open in the Conversion tab**, handed over from the campaign side.

The order is:

1. On the **Conversion** tab, set up and run the analysis as usual, with **Run Kinetics Analysis** ticked (`app/view/conversion_sidebar.R`). Its tooltip states the data requirement: "Fits binding over time and kinact/KI. Every sample then needs a concentration and an incubation time: at least three non-zero concentrations, each with three samples at two or more time points."
2. Let the run finish and the result interface load.
3. Go to **Results → Experiments**.

If the open run has no kinetics, the tab shows only: "Run a conversion with binding kinetics on the Conversion tab, then come back here to add it to the campaign." (`app/view/campaign_main.R`). If it does, you get a line reading "*n* protein-compound complex(es) ready to register." and the button **Add this analysis to the campaign**.

Registration lives here rather than on the Conversion tab for two reasons given in the source: registration needs a campaign to be open and the Conversion tab does not know whether one is, and doing it here means you can see the campaign you are adding to while you name the run (`app/view/campaign_main.R`).

**What is actually taken from the run.** Not the result object. The nested fit structure of a full plate runs to tens of megabytes and is shaped for the result interface, not for comparison; the campaign takes only the numbers that can be ranked against the next plate's, plus enough provenance to prove where they came from (`app/logic/campaign_register.R`). Four tables are written:

| Table | One row per | Holds |
|---|---|---|
| `experiment_sample` | sample in the configuration | well, protein, compounds, concentration and incubation as declared and in SI |
| `result_binding` | measured binding point | sample, replicate, protein, compound, concentration, incubation, % binding |
| `result_kinetics` | protein–compound complex | model, kinact, KI, kinact/KI with standard errors and confidence interval, maximum binding, fit warnings |
| `result_kobs` | concentration of a complex | k_obs, its standard error, plateau |

A complex that did not fit still gets a `result_kinetics` row. That is deliberate: "we looked and it did not bind" is a campaign result, and dropping it would make the compound silently disappear from the ranking as though it had never been tested (`app/logic/campaign_register.R`).

**Everything is stored in SI.** Concentrations in M, times in s, kinact in s⁻¹, KI in M, kinact/KI in M⁻¹ s⁻¹ — whatever units the run was declared in. One plate in nM and minutes and the next in µM and seconds cannot otherwise be ranked together (`app/logic/campaign_register.R`). The units you measured in are kept on the experiment row so they can still be shown. The campaign reads them from the column labels the Conversion tab wrote ("Conc. [nM]"), not by asking you again (`app/view/campaign_main.R`).

**Compound matching.** Each result row is matched to a compound in the campaign library by name, ignoring case and surrounding whitespace, because plate configurations are typed by hand and "Cmp1 " is the same compound as "cmp1" (`app/logic/campaign_register.R`). A name with no match in the library is not an error: the result is stored anyway and still ranks, it just carries no structure.

### The registration dialogue, field by field

**Add this analysis to the campaign** opens a dialogue with these fields (`app/view/campaign_main.R`).

| Field | Default | Required | Notes |
|---|---|---|---|
| **Experiment name** | `Plate 01`, `Plate 02`, … | Yes | Must be unique within the campaign |
| **Run date** | today, as `YYYY-MM-DD` | No | Free text; not validated |
| **Operator** | your Windows username | No | |
| **Purpose** | *Primary screen* | — | One of *Primary screen*, *Hit confirmation*, *Dose-response / kinetics*, *Counter-screen* |
| **Instrument** | empty, placeholder `Synapt XS` | No | Typed as free text; one row per distinct name is created in the campaign the first time it is used, so experiments can be grouped by instrument later |
| **Method / column** | empty | No | |
| **Buffer** | empty | No | |
| **Notes** | empty | No | |

The footer has **Cancel** and **Add**.

The default name is the number of experiments already registered, plus one (`app/view/campaign_main.R`), so registering three runs in a row does not mean inventing three names.

Blank optional fields are stored as empty, not as the string "" (`blank_na`, `app/view/campaign_main.R`).

On **Add** you get a confirmation toast, "Added *name* (*n* fit(s))", and a line in the application log. Two things can refuse the registration:

| Message | Cause |
|---|---|
| "The experiment needs a name." | **Experiment name** left blank |
| "An experiment called '*name*' is already in this campaign." | The name is taken |
| "Could not read the analysis: …" | The run could not be summarised; nothing is written |

The unique name is doing real work. Registering the same plate twice would quietly double that plate's weight in every median in the ranking, so the database refuses it rather than letting it happen (`app/logic/campaign_register.R`).

### What is recorded for traceability, and why

Beyond what you type, registration stamps the experiment with the following, without asking (`app/logic/campaign_register.R`):

| Recorded | Source |
|---|---|
| **Peak tolerance**, **Max. stoichiometry**, **Preferred assignment** | the Conversion sidebar, as the run actually used them |
| Concentration unit, time unit | the run's hits columns |
| Path of the deconvolution result database | the Conversion tab |
| **SHA-256 checksum of that database** | computed at registration |
| KiwiMS version | the running build |
| Number of samples, number of binding points | the summarised run |
| Registration timestamp, UTC | the clock |

The dialogue says as much: "The deconvolution parameters, the units and a checksum of the result database are recorded with it, so this experiment stays traceable to the data it came from."

The checksum is the part worth understanding. Three parameters move a ranking without announcing themselves — peak tolerance, maximum stoichiometry and the preferred assignment — and so does re-running a deconvolution. A deconvolution database that has since been re-run against different parameters has a different checksum, and that is the only reliable way to notice that two registered experiments are not what they claim to be (`app/logic/campaign_db.R`). The file is streamed block by block rather than read into memory, so a multi-gigabyte database is not a problem. A Waters `.raw` *directory* has no single set of bytes to hash and is recorded as empty.

Fit warnings travel with each complex as plain text rather than as structured data, deliberately: nothing reads them back programmatically, and a column you can read in any SQLite browser is worth more than one that needs parsing (`app/logic/campaign_register.R`). They appear in the **Warnings** column of the ranking table.

### The settings-drift warning

A campaign records the analysis settings it expects (see the **Settings** area). When the analysis open in the Conversion tab was run under different values for **Peak tolerance [Da]**, **Max. stoichiometry** or **Preferred assignment**, the Experiments tab shows, above the button:

> "This analysis was run under a different *setting* than the campaign records. Registering it is allowed, but the ranking then mixes parameters."

Several differing settings are joined with "and a different". This is never a block — getting a run in matters more — but never silent either (`app/view/campaign_main.R`). If you see it, the honest options are to re-run the conversion under the campaign's settings (**Settings → Analysis → Apply to session**), or to register and accept that the ranking now mixes parameters, noting it in **Notes**.

The **Settings → Analysis** panel carries the matching message for the other direction: "*n* setting(s) differ from the session's saved settings. Experiments registered now are analysed under the session's."

### Removing an experiment

In **Experiments**, select a row in the table and press **Remove selected**. With nothing selected you get "Select an experiment in the table first."; on success, "Experiment removed from the campaign".

There is no confirmation step. The deletion cascades: the experiment's samples, binding points, kinetics and k_obs rows all go with it, and every ranking, plot and count recomputes immediately. The campaign's audit log keeps a line recording the removal and the name of what was removed (`app/logic/campaign_register.R`), which is the only trace left.

The experiment table itself lists, newest first: **Experiment**, **Date**, **Operator**, **Purpose**, **Samples**, **Binding points**, **Conc. unit**, **Time unit**, **Registered**.

### The quantities: kinact, KI and kinact/KI

For a covalent inhibitor that binds reversibly and then reacts, the campaign uses the standard two-parameter description:

| Quantity | Unit as stored | Meaning |
|---|---|---|
| **kinact** | s⁻¹ | The maximum rate of covalent bond formation once the compound is bound — how fast the chemistry goes at saturation |
| **KI** | M | The concentration giving half that maximum rate — how tightly the compound binds before it reacts |
| **kinact/KI** | M⁻¹ s⁻¹ | The two combined: the second-order rate constant of the whole covalent reaction, and the rate constant that governs behaviour at concentrations well below KI |

**Why the campaign ranks on kinact/KI and not on occupancy.** Percent binding is occupancy at one concentration and one incubation time, and it is a function of both. Quench the plate earlier and the order changes; use a lower concentration and it changes again. So binding at a single point cannot be compared between plates run differently. kinact/KI can: it is a rate constant of the compound and the target, not of the assay schedule (`app/logic/campaign_plots.R`).

The same argument disposes of IC50 for a covalent inhibitor, and it is worth being explicit because IC50 is what most assay software reports. For an irreversible inhibitor the apparent IC50 falls as incubation time rises and never settles — it is a measure of how long you waited as much as of the compound. Two compounds with the same IC50 at 30 minutes can differ by an order of magnitude at 2 hours. There is no incubation-independent IC50 to rank on, which is why this campaign stores none and provides no column for one.

The campaign falls back to maximum percent binding only to say that something was tested and did not react. A compound with no fit keeps its row and sits at the bottom of the ranking rather than vanishing (`app/logic/campaign_plots.R`).

**When kinact and KI are not separable.** If the concentration series did not reach saturation, KI is not identifiable from the data and only the ratio is known. In that case the fit is reported with a linear model, the kinact and KI cells are left empty, and kinact/KI is still present and still ranks. This is normal for weak fragments, not a failure.

### Ranking

The **Ranking** tab is one row per protein–compound pair, fifteen rows to a page:

| Column | Content |
|---|---|
| **Compound** | compound name as it appeared in the plate configuration |
| **Target** | protein |
| **kinact/KI [1/(M s)]** | median across experiments, four significant figures |
| **kinact [1/s]** | median across experiments where it was resolved |
| **KI [M]** | median across experiments where it was resolved |
| **Max binding [%]** | the highest binding seen anywhere, one decimal |
| **Experiments** | how many registered experiments contain this pair |
| **Warnings** | the distinct fit warnings, joined with " \| " |

Values are in SI, so a 120 nM KI reads as `1.2e-07`.

**How repeats are combined.** A compound measured on several plates has several estimates. They are combined by the **median**, not the mean: a single failed fit can be orders of magnitude out, and with two or three repeats a mean would follow it while the median does not (`app/logic/campaign_plots.R`). kinact, KI and kinact/KI are each taken as the median of the finite values present — so a compound that saturated on one plate and not on another still gets a kinact and a KI, from the plate that resolved them. **Max binding** is the maximum, not the median: it is answering "did anything happen at all, anywhere".

**Sort order.** Highest kinact/KI first. Compounds with no fit sort after all fitted ones, and among themselves by maximum binding, so an unfitted compound that reached 80 % binding sits above one that reached 5 %. Nothing is hidden.

**How compounds from different experiments are brought together.** By the pair (protein, compound name) as those strings were recorded. There is no cross-experiment normalisation, no reference compound, no plate correction: the argument is that kinact/KI is already plate-independent, and if it is not, the Coverage tab's repeat plot is where that shows up.

### Potency: the two plots

The **Potency** tab holds two plots side by side.

**Left — compounds ordered by kinact/KI.** Horizontal bars on a logarithmic x axis, labelled k_inact/K_I [M⁻¹ s⁻¹], strongest at the top. Compound names run down the vertical axis so they read without rotation. Only compounds with a fit appear, and only the **top 30**. Hovering gives the name and the value.

The whiskers mean one of two things, and this matters when you compare bars:

| Case | Whisker |
|---|---|
| Compound measured in more than one experiment with a fit | The **range**: from the lowest to the highest value observed, drawn around the median. Not a confidence interval |
| Compound with exactly one fit | ±1.96 × the standard error of that single fit |
| Neither available | No whisker |

In both cases the whisker answers the same question — how much would you bet on this order (`app/logic/campaign_plots.R`).

**Right — kinact against KI.** KI on the x axis, kinact on the y axis, both logarithmic, each compound a labelled point. The dotted grey diagonals are **lines of constant kinact/KI**, placed one per decade across the range the data actually spans.

This is the plot the ranking cannot replace. Two compounds of equal potency can sit far apart along the same diagonal: one binds tightly and reacts slowly, the other binds weakly and reacts fast. They are not interchangeable starting points. For a covalent campaign the usual direction of travel is **up and to the left** — more affinity, less intrinsic reactivity — because reactivity without affinity is what makes a compound promiscuous and what will cost you later in selectivity counter-screens (`app/logic/campaign_plots.R`).

**Only compounds whose fit saturated appear here.** Without saturation KI is not identifiable, and plotting such a compound would place it at an invented KI. If nothing saturated, the panel says so: "No compound has both k_inact and K_I resolved. A fit that did not saturate gives only k_inact/K_I." Compounds missing from this plot but present in the ranking are precisely the ones whose concentration series needs extending.

### Coverage: what has been measured, and whether it agreed

**Left — the coverage heat map.** Compounds down the vertical axis, experiments along the horizontal, each cell coloured by the highest binding seen for that compound in that experiment, on a fixed 0–100 % scale. Empty cells are drawn as gaps, not as zero.

Read the gaps as much as the colours. A campaign is a grid that fills in, and the empty cells are the plan's remaining work (`app/logic/campaign_plots.R`). If more than **60** compounds have results, the map keeps the 60 with the highest binding and drops the rest without saying so — a grid of several thousand rows is unreadable, and the ones worth looking at are the hits.

**Right — the same compound across plates.** One line per compound, kinact/KI on a logarithmic axis, across the experiments that measured it. Only compounds measured in **at least two** experiments appear.

This is the campaign's own error bar, and it is the honest one. A compound whose kinact/KI moves by a factor of five between plates is telling you something the single-plate confidence interval never did (`app/logic/campaign_plots.R`). Use the observed spread between repeats as the resolution of your ranking: a ranking read more finely than that spread is reading noise.

### Empty states

Every plot in this area has to survive being asked for before any data exists, because a campaign is created empty and the Results area is reachable at once. The message tells you which step is missing:

| Message | Means |
|---|---|
| "No results in this campaign yet" | No experiment registered (Ranking bar chart, kinact/KI plot) |
| "No experiments registered yet" | No experiment registered (Coverage, repeats) |
| "No compound in this campaign has a kinact/KI fit yet" | Experiments exist, no fit succeeded |
| "No kinact/KI fits to compare yet" | As above, from the repeats plot |
| "No compound has been measured on more than one plate yet" | Nothing to compare; register a repeat |
| "No compound has both k_inact and K_I resolved. A fit that did not saturate gives only k_inact/K_I." | Fits exist but none saturated |
| "Import a compound library to track progress" | Overview progress bar, with no library loaded |

### Things that catch people out

- Registration only works while the analysis is still open in the Conversion tab. The campaign reads it live from the session (`conversion_sidebar_vars$result_list()`, app/view/campaign_main.R). Session state is parked for a dropped browser connection for up to 12 hours (app/logic/session_restore.R), but closing KiwiMS loses it. There is no way to register a finished run later from a saved file — you would have to re-run the conversion.
- The default experiment name is the count of experiments plus one (app/view/campaign_main.R). Delete 'Plate 02' out of three and the next default is 'Plate 03', which already exists, and the registration is refused until you change the name.
- The ranking groups by the exact protein and compound strings as recorded (app/logic/campaign_plots.R), with no case folding — while matching a result to a library compound IS case- and whitespace-insensitive (app/logic/campaign_register.R). 'Cmp1' on one plate and 'cmp1' on the next therefore link to the same library compound but appear as two separate rows in the ranking, each with one experiment.
- The repeats plot on the Coverage tab groups by compound name alone, ignoring the protein (app/logic/campaign_plots.R). One compound run against two different targets is drawn as a single trace, as though it were a repeat.
- The bar chart on the Potency tab shows only the top 30 fitted compounds, and the coverage heat map only the 60 compounds with the highest binding. Neither cap is shown in the interface and neither is adjustable (app/logic/campaign_plots.R, 413).
- The whisker on a single-experiment bar is 1.96 x the standard error, not the bootstrap confidence interval. The bootstrap interval IS stored at registration (ratio_ci_lo / ratio_ci_hi) but the Results query does not select it (app/view/campaign_main.R), so the plot cannot use it.
- Remove selected deletes immediately, with no confirmation prompt, and the cascade takes the experiment's samples, binding points, kinetics and k_obs rows with it. Only a line in the campaign's audit log survives.
- Registering an experiment does not link it to a planned plate: plate_id is never supplied in the registration call (app/view/campaign_main.R), so it stays empty, and nothing advances a plate's status to 'done' in the Plan area. The plan and the registered experiments are tracked independently.
- Only the deconvolution database is checksummed in practice. config_path, config_sha256, settings_json and temperature_c are columns on the experiment table but the registration dialogue never supplies them, so they are stored empty (app/logic/campaign_register.R).
- Neither checksum is shown anywhere in the interface. To compare two experiments' deconvolution databases you have to open the campaign .db in a SQLite browser and read decon_db_sha256 yourself.
- There is no export button on the ranking or experiment tables — the DataTables controls are limited to paging, information and the table itself (dom = "tip", app/view/campaign_main.R), and there is no campaign report. The campaign SQLite file is the export.
- If an experiment registers with every kinetic constant blank, suspect the units. A concentration or time unit that is missing or outside M/mM/μM/nM/pM and s/min stores the experiment unscaled with its unit recorded as empty, rather than guessing molar and ranking the compounds backwards (app/logic/campaign_register.R; app/logic/conversion_functions.R).


---

## 6. Settings and profiles

A campaign ranks every compound it has ever seen against every other one. That ranking is only meaningful if every experiment in it was processed the same way: a peak tolerance changed halfway through a campaign does not announce itself in the ranking, it just moves compounds. The Settings area is where a campaign records the analysis parameters it expects to be ranked under, where you push those parameters into the session before a run, and where you see at a glance whether the session you are about to run has drifted away from them.

### Why a campaign carries settings at all

Every number in the Results area — the ranking, the potency plots, kinact and KI — is derived from peaks that UniDec picked and that the conversion then assigned to a protein, a compound and a stoichiometry. Each of those steps has parameters, and each of those parameters moves the answer:

- The deconvolution parameters decide which masses exist at all.
- The conversion parameters decide which of those masses is called a complex, and at what stoichiometry.
- The kinetics thresholds decide whether kinact and KI are reported separately or only as the ratio kinact/KI.

All three move a ranking, so all three belong to the campaign. Comparing kinact/KI from a plate processed at 3 Da tolerance against one processed at 8 Da is not a comparison; it is two different assay readouts on one axis. The campaign therefore stores the whole settings list it was created under, and offers to hand it to the session that opens it.

Two design decisions follow from this and are worth knowing before you use the area:

1. **Opening a campaign does not silently change your settings.** Opening a file is not by itself a request to change what every other tab in KiwiMS runs on, and a silent change there is the kind that costs a day to find. You apply the campaign's settings deliberately, or you tick a box once asking for it to happen on open.
2. **Applying a campaign's settings never overwrites your own.** They are written as a settings profile of their own, named after the campaign, so moving between campaigns is reversible.

### Where the area is

With a campaign open, pick **Settings** in the campaign sidebar's area list. The area has a single tab, **Analysis**, which holds three controls and one table:

| Control | What it does |
| --- | --- |
| **Apply to session** | Makes the campaign's recorded settings the active settings of the app, as a profile named `Campaign: <campaign name>`. |
| **Take from session** | Records your currently **saved** settings as the campaign's. |
| **Apply when opened** | Tick box. When ticked, opening this campaign file applies its settings automatically. |

Below them sits a one-line note saying where the session stands, and under that the difference table. The help button at the right of the tab strip opens the **Campaign Settings** page, which repeats the short form of all of this.

The controls appear only while a campaign is open. With no campaign open the main panel shows the **No campaign open** placeholder instead.

### What a campaign stores

The snapshot is taken whole, not cherry-picked: every key that exists in KiwiMS's own settings defaults is recorded. At the time of writing that is the twenty-four settings below. The names in the first column are exactly the labels the difference table uses.

**Conversion — which peak is called what**

| Setting | Default | What it does |
| --- | --- | --- |
| Peak tolerance [Da] | 3 | Largest deviation allowed between a detected peak and a predicted mass (a declared protein mass, or that mass plus n times a compound's mass shift). Outside it, the peak is unmatched. Widen it and decoy peaks start being called complexes; narrow it and real complexes drop out and read as 0 % binding. |
| Max. stoichiometry | 4 | The highest n searched for, i.e. how many copies of a compound may sit on one protein. It also sets how far the mass range has to reach. |
| Preferred assignment | Lowest stoichiometry | Which reading is preferred when one peak fits a compound in more than one way (133 Da × 2 and 266 Da × 1 land on the same mass). The three rules are **Lowest stoichiometry**, **Closest mass** and **Declared shift order**. The preferred reading names the peak in the hits table, the spectra and the Mass Shifts card; the binding percentage is the same whichever reading names it. |

**Deconvolution — which masses exist**

| Setting | Default | What it does |
| --- | --- | --- |
| Min. charge state | 1 | Lowest charge state UniDec may assign. |
| Max. charge state | 100 | Highest charge state UniDec may assign. It has to reach max mass ÷ min m/z (60,000 / 710 ≈ 85). Set too low, the high charge states of a large protein are forced onto wrong masses: at 50, 44 kDa proteins showed artefact peaks about 430 Da apart and fake half-mass peaks as the tallest in the 10–60 kDa window. |
| Lower range [m/z] | 710 | Lower bound of the m/z data fed to the deconvolution. |
| Upper range [m/z] | 1100 | Upper bound of the same. |
| Lower mass [Da] | 10000 | Lower bound of the zero-charge mass spectrum UniDec may produce. |
| Upper mass [Da] | 60000 | Upper bound. It must reach the heaviest complex looked for: protein plus Max. stoichiometry times the largest mass shift. Too narrow cuts complexes off; far too wide lets m/z peaks be explained by artefacts at half or twice the true mass. |
| Elution start [min] | not set | Start of the retention-time window summed before deconvolution. Blank reads from the first scan. |
| Elution end [min] | not set | End of that window. Blank reads to the last scan. No fixed window is safe across methods, which is why the default is blank. |
| Detection window | 40 | A point counts as a peak only if it is the highest point within ± this window. Keep it below the smallest mass difference you need resolved — the smallest compound mass shift, and the spacing of declared protein masses. A complex peak inside the window of a taller unbound peak is not reported and reads as 0 % binding. |
| Peak normalization | 2 | How reported peak intensities are scaled: 0 none, 1 tallest peak to 100, 2 all peaks sum to 100. Binding, Correct and Unmatched are intensity ratios and do not change with it; only the displayed intensities do. |
| Peak threshold | 0.05 | Minimum peak height as a fraction of the tallest point of the deconvoluted spectrum. A peak below it counts as zero, so binding snaps to 0 % (complex missed) or 100 % (unbound missed). The default was moved down from 0.07 because 0.05 removed most of that clipping across the test corpus while raising the decoy false-hit rate by at most 2.5 points. |
| Sample rate [Da/bin] | 0.5 | Spacing of the mass axis. Every reported peak mass is a multiple of it, so keep it well below the peak tolerance or rounding alone can push a peak out of tolerance. Smaller is slower. |
| Keep UniDec output files | no | Whether the raw UniDec output is retained after a run. |
| Default input folder | not set | The folder the deconvolution input picker opens in. |

**Kinetics — how a fit is reported**

| Setting | Default | What it does |
| --- | --- | --- |
| Curvature alpha | 0.05 | Significance level of the F-test that prefers the hyperbolic global model over the straight line. Below it, kinact and KI are told apart; above it only kinact/KI is reported. |
| Plateau reached | 0.7 | Fraction of its plateau a concentration's curve must reach within the measured time to be given a plateau of its own in the global fit. Curves still rising share one plateau. |
| Plateau spread [%] | 10 | Spread between fitted plateaus above which the "Plateaus differ" warning is raised. The model assumes one maximum occupancy. |
| KI max. relative SE | 0.5 | Largest relative standard error of KI at which kinact and KI are still reported separately. 0.5 means ±50 %. |
| KI over highest conc. | 2 | How far above the highest tested concentration KI may lie and still be reported separately. Beyond it, KI is extrapolation. |
| Bootstrap refits | 999 | Residual-bootstrap refits behind the 95 % confidence intervals. 999 makes the interval ends whole order statistics (25th and 975th). |
| Bootstrap convergence | 0.8 | Fraction of refits that must converge before any confidence interval is reported. |

The settings live under a key in the campaign file's `meta` table rather than in a table of their own. That is deliberate: a new table would mean a schema bump, and KiwiMS refuses to open a campaign written by a newer build, so bumping would make every campaign written by this version unopenable on an older install. A `meta` key an older build has never heard of is simply ignored by it.

### Settings profiles, and the one a campaign owns

KiwiMS keeps its analysis settings in named **profiles**. The list is at the top of the **Settings** dialog (the gear button in the top navigation bar), in the row labelled **Profile**. One profile, **Default**, always exists and can be neither renamed nor deleted. Picking a profile loads its saved values and drops anything you had typed but not saved. **Add new…** at the end of the list saves the fields below as a new profile. **Save** writes the fields to the selected profile and shows `Settings saved to profile <name>.`

A campaign's settings are a profile like any other, with one convention: the name is the campaign's name with `Campaign: ` in front of it. A campaign called RACA2 owns a profile called `Campaign: RACA2`. The prefix is there so you can tell at a glance, in the profile list, which entries belong to a campaign and which are your own.

That means the round trip is simple and reversible:

1. Your own profile holds your own settings and is never written to by the campaign module.
2. **Apply to session** creates or overwrites `Campaign: <name>` and makes it active.
3. To go back, open **Settings**, pick your own profile in the **Profile** list, and close the dialog. Nothing else is needed; switching the profile is itself the undo.

### Apply to session

Use this before you run the plates for a campaign.

1. Open the campaign.
2. Go to **Settings → Analysis**.
3. Read the difference table so you know what is about to change.
4. Press **Apply to session**.

What happens: the campaign's recorded settings are written to the profile `Campaign: <campaign name>`, that profile becomes the active one, and the Conversion and Deconvolution sidebars rebuild their forms from it. A toast confirms with `Settings profile Campaign: <name> is now active.` and the action is written to the session log as `Campaign settings applied as profile: Campaign: <name>`.

The rebuild of the sidebars matters and is worth stating plainly. If the campaign's profile is already the active one — which is exactly the case after an auto-apply on open, when you have since edited a value by hand and want the campaign's value back — pressing **Apply to session** still forces those forms to reload. Without that, the toast would say the campaign's settings were in force while the next run actually used your edited values.

If the campaign carries no settings at all, nothing is applied and you get `This campaign has no settings to apply.` instead.

### Take from session

Use this when the campaign was created before the parameters settled, or when you have deliberately retuned the analysis and want the campaign to be ranked under the new parameters from here on.

1. Open the app **Settings** dialog, set the parameters you want, and press **Save**. This step is not optional — see below.
2. Go back to the campaign's **Settings → Analysis**.
3. Press **Take from session**.

The campaign's stored snapshot is replaced with your currently saved settings, the difference table empties, and a toast says `The campaign now carries the session's saved settings.` The log records `Campaign settings taken from the session`.

Two things to be aware of. First, this reads your **saved** settings, from whichever profile is currently active — not whatever is typed into the Conversion sidebar at that moment. If you changed a value in the Settings dialog and dismissed it without saving, the campaign will not pick that value up. Second, it takes the active profile's values whatever that profile is. If you applied campaign A's settings earlier and then press **Take from session** inside campaign B, you have just copied A's parameters into B. That is sometimes exactly what you want; it is never what you want by accident.

Taking new settings does not re-analyse anything already registered. Experiments already in the campaign keep the numbers they were registered with; only runs registered from now on will have been processed under the new values.

### Apply when opened

The **Apply when opened** tick box is stored in the campaign file, not in your settings, so it travels with the campaign. It is off unless you ask for it, and the reason is the one given at the top of this chapter: opening a file should not quietly change what the Conversion and Deconvolution tabs run on.

Tick it for a campaign you work on exclusively — a dedicated screening project where the campaign's parameters are simply the parameters. Leave it off if you move between campaigns, or if you also use KiwiMS for one-off analyses, because an auto-applied profile is a change you did not watch happen.

The box can also be set at the moment a campaign is created, as **Apply these settings whenever this campaign is opened** in the **New screening campaign** dialog. If it is ticked there, the settings are applied immediately on creation as well.

When the box is ticked, opening the campaign applies the settings **after** the campaign has opened, and the apply is guarded. If the settings file cannot be written — a second copy of KiwiMS holding it, a redirected profile folder that is offline — the campaign still opens and you get a warning toast, `The campaign opened, but its settings could not be applied.`, with the reason in the log. Without that guard you would have a campaign that refuses to open, and no way to reach the switch that would stop it trying, because the switch lives inside the campaign.

Note that ticking or unticking the box does not refresh the panel. That is intentional: rebuilding the controls under your cursor as you tick a box is worse than leaving them alone. The value is written to the campaign file immediately regardless.

### The difference table

The table under the buttons has three columns:

| Column | Contents |
| --- | --- |
| **Setting** | The setting's label, as used in the tables above. |
| **Campaign** | The value the campaign recorded. |
| **Session** | The value in your currently saved settings. |

Only rows that **differ** are listed. A table of twenty-four rows that agree hides the two that do not, so agreement is shown by the table being empty rather than by a column of ticks. A blank elution window reads as `not set`; logical settings read as `yes` or `no`.

The line above the table tells you which of three states you are in:

| What the line says | What it means |
| --- | --- |
| `This campaign carries no settings yet. Take them from the session to record the ones it is ranked under.` | No snapshot stored — a campaign created by a build older than this feature. The table is empty, and **Apply to session** will refuse. |
| `The session's saved settings match this campaign.` | Nothing differs. |
| `N setting(s) differ from the session's saved settings. Experiments registered now are analysed under the session's.` | N rows are shown. Note the second sentence: the session wins. The campaign's record is a statement of intent, not a lock. |

The table recomputes both when the campaign is written to and when you save settings anywhere in the app, so it cannot go stale behind your back: change a value in the Settings dialog, come back, and the comparison is current.

One limitation to hold on to. The comparison is against your **saved** settings. A value typed into the Conversion sidebar and not saved is what the next run actually uses, and the difference table cannot see it. That gap is what the drift warning covers.

### The drift warning on the Experiments tab

Go to **Results → Experiments** with a finished conversion loaded on the Conversion tab. Above the experiment table you get a toolbar reading `N protein-compound complex(es) ready to register.` and the button **Add this analysis to the campaign**.

If the parameters the Conversion sidebar is actually holding differ from what the campaign recorded, a line appears underneath:

> This analysis was run under a different Peak tolerance [Da] than the campaign records. Registering it is allowed, but the ranking then mixes parameters.

With more than one parameter adrift, the names are joined: "…a different Peak tolerance [Da] and a different Max. stoichiometry than the campaign records."

Three points about this warning:

- It checks exactly three parameters — **Peak tolerance [Da]**, **Max. stoichiometry** and **Preferred assignment** — because those are the ones the Conversion sidebar exposes live and the ones that most directly move an assignment. It does not check the deconvolution or kinetics parameters at registration time.
- It reads the sidebar's live values, not your saved settings. This is the one place in the campaign module that sees what the run really used.
- It never blocks anything. Getting a run into the campaign matters more than parameter hygiene, so registration goes ahead; the warning only makes sure the mixing is not silent. If you see it, the honest responses are to re-run the conversion under the campaign's parameters, or to press **Take from session** and accept that the campaign is now ranked under the new ones.

The warning does not appear if the campaign carries no stored settings, and it does not appear when there is no finished conversion to register — you get the placeholder "Run a conversion with binding kinetics on the Conversion tab, then come back here to add it to the campaign." instead.

### Setting the parameters when the campaign is created

The **New screening campaign** dialog (sidebar, **New campaign**) asks for three analysis parameters directly, seeded from whatever you are already working with:

- **Peak tolerance [Da]**
- **Max. stoichiometry**
- **Preferred assignment**

These three are prompted because they are the ones that move a ranking most visibly, and because they should be settled once rather than drifting run by run. The remaining twenty-one settings are taken silently from your active profile as it stands at that moment. A dialog asking for twenty-four parameters before a campaign exists is a dialog nobody fills in honestly, so the prompt is deliberately short.

The settings are written after the campaign file exists, and a failure to write them is never allowed to take the campaign down with it: a campaign without settings is usable, a half-created one is not. If the write fails, the campaign is created, the failure goes to the log as `Campaign settings not stored: …`, and the Settings area will tell you the campaign carries no settings yet. **Take from session** fixes it.

### What is recorded with each experiment

When you register a run, the confirmation dialog states: "The deconvolution parameters, the units and a checksum of the result database are recorded with it, so this experiment stays traceable to the data it came from."

In the campaign file, the `experiment` row does carry the three conversion parameters the run used (`peak_tolerance`, `max_multiples`, `hit_preference`), the path and SHA-256 of the deconvolution result database, the declared concentration and time units, and the KiwiMS version. Two caveats you should know rather than discover:

- The row's `settings_json` column — intended to hold the full settings snapshot for that one experiment — is left empty by the registration path in the application. Only the three conversion parameters are actually filled in per experiment.
- Nothing in the user interface currently displays those three per-experiment parameters. The **Experiments** table shows name, date, operator, purpose, sample and binding-point counts, units and registration time. To read back the parameters of a single registered experiment you would have to query the campaign file directly.

So the practical position is: the campaign-level snapshot in the Settings area is the record you work from, and the drift warning is your guard at the moment of registration. Per-experiment parameter archaeology after the fact is not something the interface supports today.

### A suggested working routine

1. Create the campaign once, with the peak tolerance, max stoichiometry and preferred assignment you intend to use throughout. Leave **Apply these settings whenever this campaign is opened** unticked unless this is the only campaign you work on.
2. Before each session of plate processing: open the campaign, go to **Settings → Analysis**, check the difference table is empty, and if it is not, press **Apply to session**.
3. Process the plates on the Deconvolution and Conversion tabs.
4. Register each run from **Results → Experiments**. If the drift line appears, stop and work out why before pressing **Add this analysis to the campaign**.
5. When you are done, open the app **Settings** dialog and pick your own profile again in the **Profile** list, so the next piece of unrelated work does not quietly run under the campaign's parameters.
6. If you deliberately retune the analysis mid-campaign, press **Take from session** and write what changed and why into the campaign's objective or the notes of the first experiment registered under the new parameters. The campaign stores one snapshot, not a history of them.

### Things that catch people out

- The difference table compares the campaign against your SAVED settings only. A value typed into the Conversion sidebar and not saved is what the next run actually uses, and the table will still say the session matches. Only the drift line on Results -> Experiments sees the live sidebar values, and only for peak tolerance, max stoichiometry and preferred assignment.
- "Apply to session" changes the app's active settings profile globally and the change is written to disk. It survives closing the campaign and restarting KiwiMS. Nothing switches it back for you; you must pick your own profile again in the Settings dialog's Profile row.
- The snapshot is taken whole, so it includes "Default input folder" and "Keep UniDec output files". Applying a campaign's settings therefore also changes which folder the deconvolution input picker opens in. Those two rows will also show up in the difference table even though neither affects a result.
- "Take from session" reads whichever profile is currently active. If you applied campaign A's settings and then press "Take from session" inside campaign B, you have copied A's parameters into B.
- Each campaign you apply leaves a "Campaign: <name>" profile behind in the global profile list. They accumulate. To remove one, open the Settings dialog, select it in the Profile list (which makes it active), then press Delete. The Default profile cannot be deleted.
- Registering an experiment under drifted parameters is never blocked. The warning is advisory by design: getting the run in matters more than the mixing, but it is never silent.
- Pressing "Apply to session" when the campaign's profile is already active still forces the Conversion and Deconvolution forms to reload. This is the only way to undo a hand edit you made after an auto-apply on open.
- Ticking or unticking "Apply when opened" does not refresh the panel, but the value is written to the campaign file immediately.
- If auto-apply-on-open fails (settings file locked by a second KiwiMS, offline roaming profile), the campaign still opens and you get a warning toast rather than a dead campaign.
- A campaign file written by an older KiwiMS build has its stored settings put through the same migration as your own profiles when they are read. A stored value that happens to equal a superseded default (max charge 50, peak threshold 0.07) is dropped and the current default takes its place, so the Campaign column may not show the number that was written.
- Taking new settings into a campaign does not re-analyse anything. Experiments already registered keep the numbers they were registered with, and the campaign stores one snapshot rather than a history, so there is no record in the file of what the settings used to be.
- The per-experiment settings_json column exists in the campaign database but is never populated by the application's registration path; only peak_tolerance, max_multiples and hit_preference are stored per experiment, and no screen displays them.


---

## 7. Reference and troubleshooting

This chapter is for the moment something goes wrong. It lists every message the Campaign tab can put in front of you, in the exact words the software uses, with the cause and the fix for each. It also covers the things that have no message at all: what happens when two copies of KiwiMS have the same campaign open, how to back a campaign up when it is a live database file rather than a document, what the campaign format version means when you carry a file to a machine running an older build, and the hard limits that are built in.

### How the module tells you something is wrong

There are four separate channels, and only one of them is persistent. Knowing which is which saves time.

| Channel | Looks like | How long it stays | Written to the log? |
|---|---|---|---|
| Success toast | Green banner, top of the window | 3 seconds | Usually yes |
| Warning toast | Amber banner | 3.5 seconds | No |
| Error toast | Red banner | 6 seconds | Almost never |
| Issue list | Grey block of text inside the Import panel | Until you import or pick another file | No |
| Panel placeholder | Italic sentence where a table or plot would be | Until the cause is fixed | No |

The timings are fixed in the source (3000, 3500 and 6000 milliseconds respectively). **An error toast is not recoverable once it has faded.** If a message disappears before you have read it, repeat the action that produced it; every one of them is deterministic.

Only three campaign failures are written to the KiwiMS session log, and all three are in the sidebar: a campaign that could not be opened, settings that could not be applied on open, and settings that could not be stored when a campaign was created. Everything else that fails in the Campaign tab — a rejected structure file, a duplicate target name, a refused experiment registration — leaves no trace on disk at all. The session log itself lives under `%LOCALAPPDATA%\KiwiMS\logs\<date>\<session>\` and is readable from the **Logs** tab.

The campaign's own **History** section (Overview area) is a different thing again: it records what succeeded, never what failed. See the last section of this chapter.

### Messages when creating, opening and closing a campaign

All of these come from the sidebar's three icon buttons — **New campaign**, **Open campaign**, **Close campaign** — whose labels appear on hover.

| Message | Type | Cause | What to do |
|---|---|---|---|
| `Could not open the folder dialog.` | Error | The **Choose folder** button could not start the Windows folder dialog. On a non-Windows machine, or where the helper executable and the PowerShell fallback are both missing or blocked. | Check that security policy (AppLocker, WDAC) is not blocking `KiwiMS.FolderDialog.exe`. There is no way to type a path instead. |
| `Could not open the file dialog.` | Error | The same failure, from **Open campaign**. | As above. |
| `Give the campaign a name.` | Warning | **Create** pressed with the **Campaign name** box empty or whitespace. | Type a name. It becomes the file name as well as the campaign's name. |
| `Choose a folder for the campaign file.` | Warning | **Create** pressed with no folder chosen, or with a folder that has since been deleted or disconnected. | Press **Choose folder** again. The chosen path is shown under the button; before you choose anything it reads `No folder chosen yet.` |
| `A file already exists at: <full path>` | Error | A campaign of that name is already in that folder. KiwiMS refuses to overwrite, deliberately: a campaign is months of work and a file dialog makes it far too easy to pick the wrong one. | Change the campaign name, or choose a different folder. To continue an existing campaign, close the dialog and use **Open campaign**. |
| `Folder does not exist: <folder>` | Error | The folder was removed or the share went offline between choosing it and pressing **Create**. | Re-choose the folder. |
| `A campaign needs a name.` | Error | Reached only if the name is lost between the dialog and the file creation; the warning above normally catches this first. | Retry with a name. |
| `This is not a KiwiMS campaign file: <file name>` | Error | The file you picked is not a campaign: a deconvolution `.db`, a spreadsheet, anything. KiwiMS checks that the `campaign`, `meta` and `experiment` tables all exist before touching the file, so you get a sentence rather than a driver stack trace. | Pick a file with the `.kiwicamp` extension. The extension is not what is checked — the contents are — but it is what distinguishes a campaign from the per-run `.db` files the deconvolution writes, which look identical in a file dialog. |
| `This campaign was created by a newer version of KiwiMS (campaign format N, this build reads M). Please update KiwiMS to open it.` | Error | See *Campaign format version*, below. | Update KiwiMS on this machine. Do not attempt to force the file open. |
| `Not a KiwiMS campaign file: <full path>` | Error | The file has the campaign tables but no `schema_version` row in `meta`. A hand-edited or partially copied file. Note the full path here, where the message above shows only the file name — that is how you tell these two apart. | The file is damaged. Restore from a backup. |
| `The campaign opened, but its settings could not be applied.` | Warning | The campaign had **Apply these settings whenever this campaign is opened** ticked, but the user settings store could not be written — most often a second copy of KiwiMS holding it, or a redirected profile that is offline. The campaign itself is open and fully usable. | Work on; apply the settings by hand later from the **Settings** area. This one *is* written to the session log, with the underlying reason. |

Two more sentences are states, not errors. The sidebar shows `No campaign open` when none is, and `The campaign file is no longer there.` when the file that was open has been moved, renamed or deleted underneath the app. In the second case the panels on the right go blank rather than erroring; close the campaign and open it from its new location.

### Messages when adding a target or a structure

From **Target → Targets → Add target**.

| Message | Type | Cause | What to do |
|---|---|---|---|
| `Give the target a name.` | Warning | **Add** pressed with **Name** empty. | Name it. |
| `A target called '<name>' is already in this campaign.` | Error | Target names are unique within a campaign. | Use a different name. A counter-screen protein that is the same gene as the primary target needs its own distinct name — for example `RACA` and `RACA (counter)`. |
| `The target needs a name.` | Error | As the warning above, reached from the storage layer. | Retry with a name. |

The structure file is checked **before** the target is written, so a bad file costs you one correction rather than a target you then have to delete. These five messages all arrive as warning toasts while the dialog is still open:

| Message | Cause | What to do |
|---|---|---|
| `A structure file must be one of: .pdb, .ent, .cif, .mmcif, .mcif.` | The file's extension is not one of the five text formats. Binary formats — `.mmtf`, `.bcif` — are deliberately absent, because the embedded viewer refuses them outright. | Download the text form. From RCSB that means the plain PDB or mmCIF file, not the binary CIF. |
| `That structure file is empty.` | Zero bytes, or the size could not be read. | A failed download. Fetch it again. |
| `That structure is 23.4 MB; the limit is 20 MB.` (your figure) | Over the 20 MB cap. | See *Limits*, below. Strip the file to the chains you need, or attach nothing and keep working from the sequence. |
| `That file is binary, not a text structure file.` | A NUL byte was found. The file is binary whatever its name says — commonly a `.bcif` or `.mmtf` renamed, or a compressed file not unpacked. | Unpack or re-download as text. |
| `No atom records in that file.` | The text has no `ATOM`/`HETATM` records (PDB, ENT) or no `_atom_site` block (CIF). | This is almost always the wrong file: a FASTA sequence, a PDF, or — very commonly — an HTML error page that a download tool saved under a `.pdb` name. Open the file in a text editor and look at the first few lines. |

One further message comes from the viewer rather than from the upload check:

`That structure could not be drawn: <message from the viewer>`

The file passed the checks on upload, is stored in the campaign, but the 3D engine could not parse it. The trailing text is the engine's own, so it varies. Without this message a structure the viewer cannot read would show an empty black box and no explanation at all.

Finally, a target with both a sequence and a declared mass may show an amber note under its card rather than a toast:

> The declared mass differs from the bare sequence by 24130 Da. Modifications, tags or a cleaved signal peptide explain some of that; a gap this size is worth checking.

The threshold is 2000 Da. The sequence mass KiwiMS computes is the bare chain — no disulfides, no cleaved signal peptide, no glycans, no tag — so a real intact mass legitimately differs. A gap of tens of kilodaltons is a transposed digit or the wrong construct, which is what the note is for. It never blocks anything.

### Messages when importing or adding compounds

**Library → Import** reads the file, guesses which column is which, and shows you the result before anything is written. Problems found at that stage appear as a grey **issue list** above the preview table, not as toasts, and none of them stops the import:

| Issue text | Meaning |
|---|---|
| `The file contains no rows.` | The file parsed but held no records. For a CSV whose delimiter was misdetected this is the symptom you see. |
| `14 row(s) have no name or catalogue number and will be skipped.` | A compound with no name cannot be keyed, matched to a config or ranked. The catalogue number is used as a fallback name first; these rows had neither. |
| `3 duplicate compound name(s) will be skipped: BI-8925, MLN-4760` | Names repeated within the file. The first occurrence is kept. Up to five names are listed. |
| `No usable compounds left after validation.` | Everything was skipped. Usually the name column was mapped to the wrong source column. |
| `17 compound(s) have neither a formula nor a SMILES: their mass shift cannot be computed and has to be entered by hand.` | Without one of the two there is nothing to compute a mass shift from. |
| `22 compound(s) have no recognised warhead: choose one to get a mass shift.` | The warhead guess is a regular expression over the SMILES string, not substructure matching: it misses warheads written in an unusual atom order or through a ring closure. It is a suggestion, not a verdict. |

Pressing **Import into campaign** can then fail outright:

| Message | Type | Cause | What to do |
|---|---|---|---|
| `Could not read the file: <reason>` | Error | The file could not be parsed at all. | Check the extension matches the contents. A `.xlsx` that is really a CSV fails here. |
| `The library needs a name.` | Error | The **Library name** box is empty. It is pre-filled from the file name, so this means it was cleared. | Type a name. |
| `There are no compounds to import.` | Error | Every row was skipped by the checks above. | Correct the file. |
| `A library called '<name>' is already in this campaign.` | Error | Library names are unique within a campaign. | Rename — `Enamine covalent v2`, for instance. Nothing is partially written: the whole import is one transaction. |

**Library → Add** takes compounds typed or pasted in, one per line, optionally with a formula after a comma.

| Message | Type | Cause | What to do |
|---|---|---|---|
| `Enter at least one compound name.` | Warning | The box held only blank lines. | Type at least one name. |
| `Those compounds are already in the campaign.` | Warning | Every name you pasted is already in that library. This is **not** an error: pasting a list that overlaps one entered earlier adds what is new and says so when nothing is. | Nothing. If you expected new compounds, check for a trailing space or a changed spelling — matching ignores case and surrounding whitespace, but nothing else. |
| `The compounds need a library to go into.` | Error | The library-name box beside the button was cleared. It defaults to `Added by hand`. | Put a name back. |
| `There are no compounds to add.` | Error | Nothing survived trimming and de-duplication. | Check what you pasted. |

### Messages when planning plates and printing sheets

| Message | Type | Cause | What to do |
|---|---|---|---|
| `There is nothing to save.` | Error | **Save plates to campaign** pressed with an empty layout. | Choose at least one compound, one concentration and one time point. The layout table above the button shows what will be saved. |
| `There are no plates to print.` | Uncaught | Plate sheet requested for a campaign with no plates. | This one has no toast behind it: the download path is not guarded, so instead of a banner you get a browser download error. It is only reachable if the plates are deleted between the page drawing and the download starting, because the **Plate sheet (print to PDF)** button is hidden when there are no plates. |
| `Unsupported plate format: <n> (KiwiMS plans 96- and 384-well plates).` | Error | A plate format other than 96 or 384. | Not reachable from the interface, which offers only those two. If you see it, the campaign file has been edited outside KiwiMS. |
| `The controls alone fill a 96-well plate.` | Error | More control wells than the plate holds. | Not reachable from the interface, which uses a fixed four control wells per plate (two vehicle, one positive, one blank). |

The plate sheet is an HTML file, not a PDF. Open it and press Ctrl+P, then choose Save as PDF; the page is already set to A4 landscape, one plate per page. This is deliberate — a real PDF of a table needs a LaTeX toolchain that would add hundreds of megabytes to an installer that is already over 700 MB. The stylesheet is inlined so the sheet still has its grid when opened from a USB stick in a lab with no network.

### Messages when registering and removing experiments

From **Results → Experiments**.

| Message | Type | Cause | What to do |
|---|---|---|---|
| `Could not read the analysis: <reason>` | Error | The analysis open on the Conversion tab could not be summarised into campaign rows. | Re-run the conversion. Nothing has been written to the campaign. |
| `The experiment needs a name.` | Error | **Add** pressed with **Experiment name** empty. The box is pre-filled with the next free plate number (`Plate 01`, `Plate 02`, …), so this means it was cleared. | Type a name. |
| `An experiment called '<name>' is already in this campaign.` | Error | Experiment names are unique within a campaign. This is the guard that stops the same plate being registered twice and quietly doubling a compound's weight in the ranking. | If this is genuinely a different run, give it a distinct name. If it is the same run, you have already registered it — check the **Experiments** table. |
| `Select an experiment in the table first.` | Warning | **Remove selected** pressed with no row selected. | Click a row in the table, then press it again. |
| `No such experiment in this campaign.` | Error | The selected experiment was removed by another copy of KiwiMS between your click and the delete. | Refresh by switching areas; the table will be current. |

**Removing an experiment is immediate and has no confirmation step.** The database cascade deletes its samples, its binding points, its kinetics fits and its per-concentration k_obs rows with it. There is no undo inside the application. The only recovery is a file backup.

One non-blocking note can appear above the register button:

> This analysis was run under a different Peak tolerance [Da] than the campaign records. Registering it is allowed, but the ranking then mixes parameters.

Three parameters are compared — peak tolerance, maximum stoichiometry and preferred assignment — because those are the three that move a ranking. Registering is never blocked; getting a run into the campaign matters more. But a campaign whose experiments were analysed under different parameters is a campaign whose ranking compares unlike with unlike, so the note is worth acting on before you register rather than after.

### Messages in the Settings area

The **Settings** area holds the campaign's own analysis parameters against the session's saved ones. Three sentences describe the state, under the buttons:

| Sentence | Meaning |
|---|---|
| `This campaign carries no settings yet. Take them from the session to record the ones it is ranked under.` | The campaign has no stored snapshot — usually one created before this feature existed. |
| `The session's saved settings match this campaign.` | Nothing differs. |
| `4 setting(s) differ from the session's saved settings. Experiments registered now are analysed under the session's.` | The table below lists exactly which. |

The comparison is against your **saved** settings, not whatever is typed into a form at this moment.

| Message | Type | Cause | What to do |
|---|---|---|---|
| `This campaign has no settings to apply.` | Warning | **Apply to session** pressed on a campaign with no stored snapshot. | Press **Take from session** first, if the session is currently set up the way the campaign should be ranked. |

**Apply to session** does not overwrite your own settings. It writes a new settings profile named `Campaign: <campaign name>` and makes that one active, so moving between campaigns is reversible and your own profile is untouched. On success you get `Settings profile Campaign: RACA is now active.`

That profile is a side effect you should know about: **it stays in the user settings store after the campaign is closed, and it stays active.** Closing a campaign does not switch you back to the profile you were on before. If you find the Conversion tab running under parameters you did not choose, look at which profile is active.

### Two copies of KiwiMS on one campaign

A campaign file can legitimately be read by a second KiwiMS window while a first one writes, and the module is built for it. Four things make that safe.

**Write-ahead logging.** The campaign is created with `PRAGMA journal_mode=WAL`. Readers do not block the writer and the writer does not block readers, and the setting is stored in the file itself, so it applies to every later connection without being set again. WAL also survives the process being killed mid-write — on a desktop machine that means the laptop going to sleep or the launcher being closed.

**A five-second patience.** Every connection sets `PRAGMA busy_timeout=5000`. If another copy holds the write lock, yours waits up to five seconds before giving up rather than failing instantly.

**Immediate transactions.** Every write runs inside `BEGIN IMMEDIATE … COMMIT`, which takes the write lock at the start of the transaction rather than at the first write. Two copies cannot both get half way through a registration and then collide. Registering one experiment writes to five tables; half of that landing is worse than none of it, so a failure anywhere rolls the whole transaction back.

**Connections are never held open.** Each operation opens the file, does its work and disconnects, with the disconnect guaranteed even when the operation throws. This is a Windows-specific precaution: a leaked SQLite handle keeps a lock on the file until the R process ends, and you would then be unable to move or delete your own campaign.

What you will actually see if a conflict does occur: SQLite's own lock message, passed through verbatim into a red error toast. It is not one of the sentences in the tables above, and it is not written to the session log. Repeat the action; five seconds of contention is rare and a second attempt almost always succeeds.

Two warnings that the code cannot give you:

- **Nothing in the module refreshes a panel because another copy wrote.** Each window redraws when *it* writes. A second window's work appears when you switch areas or sections, not before. Two people working the same campaign at once will see stale counts.
- **A campaign on a network share is a different risk.** SQLite's locking depends on the file system honouring locks, and SMB shares have historically not done so reliably. Keep campaigns on local disk and copy them when you need to move them.

### Backing up and moving a campaign

A campaign is one file, `<name>.kiwicamp`, and that is the whole of it: the target, its sequence, its structure file, the compound libraries, the plate plans, every registered experiment with its results, the campaign's analysis settings and its history. Nothing lives outside it and nothing points out of it. The structure is stored as bytes inside the campaign rather than as a path into somebody's Downloads folder, precisely so the campaign still draws its protein after it moves to another machine.

So backing up is copying one file — with one caveat about the sidecars.

**The sidecars.** Because the campaign runs in WAL mode, SQLite creates two companion files while a connection is open:

| File | What it is |
|---|---|
| `<name>.kiwicamp` | The database |
| `<name>.kiwicamp-wal` | Committed changes not yet folded into the database |
| `<name>.kiwicamp-shm` | Shared-memory index for the WAL; of no value on its own |

KiwiMS opens and closes a connection around each operation rather than holding one, so between actions there is normally no connection open and SQLite has checkpointed and removed both sidecars. In the ordinary case you will see only the `.kiwicamp` file, and copying it is a complete backup.

The case that bites is the one where KiwiMS was killed — a crash, a forced shutdown, a power loss — while a connection was open. The `-wal` file then survives, and it holds committed work that is not yet in the main file. **Copying only the `.kiwicamp` at that moment silently loses the tail of your campaign.**

The rule that covers both cases:

1. Close the campaign in KiwiMS, or quit KiwiMS entirely.
2. Look in the folder. If a `-wal` or `-shm` file is still there, copy all three together and keep them together.
3. If only the `.kiwicamp` is there, copy it alone.

To move a campaign to another machine, copy it the same way. Nothing needs exporting, re-linking or re-importing on the far side. Open it from the sidebar and it is the same campaign, structure and all.

There is no backup, export, archive or "save a copy" command inside the Campaign module. Backing up is a file-manager job, and it should be on whatever schedule the rest of your laboratory data is on, because a campaign is months of work in a single file.

### Campaign format version

Separate from the KiwiMS version, a campaign carries a **format version** — a number stored in its `meta` table under `schema_version`, alongside `created_with`, the build that made it. This build writes and reads format **1**, which is the first.

What happens when the file and the build disagree:

| Situation | Behaviour |
|---|---|
| File's format equals the build's | Opens. Nothing happens. |
| File's format is **older** than the build's | The file is migrated in place to the build's format, then opened. Migration is one-way. (With format 1 being the first, there is nothing to migrate yet.) |
| File's format is **newer** than the build's | **Refused**, with `This campaign was created by a newer version of KiwiMS (campaign format 2, this build reads 1). Please update KiwiMS to open it.` |
| No format recorded at all | Refused as not a campaign file. |

The refusal of a newer file is the important one, and it is deliberate. Opening it would silently ignore whatever tables this build has never heard of; you would see an incomplete campaign with nothing to tell you anything was missing, and — worse — the first write would save that incomplete picture back over the complete one. Refusing costs you an update. Opening could cost you the campaign.

The practical consequence for a laboratory running more than one machine: **update every machine before any one of them creates campaigns on a newer format.** A campaign carried backwards to an older install will not open, and there is no downgrade path.

There is one piece of good news here that is easy to miss. The campaign's analysis settings are stored as a key in the existing `meta` table rather than in a table of their own, specifically so that adding them did **not** require a format bump. A key an older build has never heard of is simply ignored by it. So a campaign written by this build, with settings in it, still opens on an install that predates the settings feature — it just will not show them.

### Limits

| Limit | Value | Why |
|---|---|---|
| Structure file size | 20 MB | The structure is embedded in the page every time it is drawn, so an oversized upload is paid for on every view. Far above any single protein, far below a problem. |
| Structure formats | `.pdb`, `.ent`, `.cif`, `.mmcif`, `.mcif` | Text formats only. Binary formats are refused by the viewer outright, and would have to survive a round trip through the campaign file to get there. |
| Structure source | Upload only | KiwiMS never fetches a structure from the network. The viewer is handed file contents and a named format, never an accession code — an accession would send the viewer to RCSB, which an offline application cannot do. |
| Plate formats | 96 and 384 | A 1536-well plate needs two-letter rows, and the rest of KiwiMS reads wells as A1 to P24 only. Planning a layout the app could not later read back would be worse than not offering it. |
| Control wells per plate | 4, fixed (2 vehicle, 1 positive, 1 blank) | Not editable in the interface. They are placed on every plate, not once per campaign: a control from yesterday's plate does not say whether today's worked. |
| Replicates | 1 to 8 | Interface limit on the Plan panel. |
| History shown | Most recent 200 entries | Display only; the campaign keeps every entry. |
| Target names | Unique within a campaign | |
| Library names | Unique within a campaign | |
| Compound names | Unique **within a library**, not across the campaign | The same compound can legitimately appear in two libraries. |
| Experiment names | Unique within a campaign | The guard against registering the same plate twice. |
| Campaign file name | Windows-illegal characters replaced with `-`, truncated at 120 characters | Operators name campaigns with colons and slashes. |

The compound library import accepts, through the file picker, `.sdf`, `.smi`, `.smiles`, `.csv`, `.tsv`, `.txt`, `.xlsx` and `.xls`. The reader underneath also understands `.xlsm`, `.sd` and `.mol`, but the picker will not offer them.

Delimited text files are sniffed rather than assumed: whichever of comma, semicolon or tab occurs most often in the header line wins. A German-locale Excel CSV, which uses semicolons, imports correctly without being edited first.

### What the campaign records about itself

**Overview → History** shows the campaign's own append-only log. It is the cheapest answer to "why do these two numbers differ", and it travels inside the file, so it is still there on another machine a year later.

| Action | Written when | Detail column holds |
|---|---|---|
| `campaign_created` | The campaign file is made | The campaign name |
| `target_added` | A target is added | The target name |
| `library_imported` | A library file is imported | Library name and compound count |
| `compounds_added` | Compounds are typed or pasted in | Library name and the number actually added |
| `plates_planned` | A plan is saved | Plate and well counts |
| `experiment_registered` | A run is registered | Experiment name, fit count, binding-point count |
| `experiment_removed` | A run is unregistered | The experiment name |

Each row also carries the UTC timestamp and the Windows user name of whoever did it.

Two things to understand about it. First, **it records successes only** — a failed import leaves no line. Second, **writing a history line can never take down the action it describes**: if the log write fails, the import or registration still stands. The history is evidence, not a control.

Separately, every registered experiment stores a SHA-256 checksum of the deconvolution database and of the config file it came from, along with the KiwiMS build that registered it and the deconvolution parameters in force. That is what lets you prove, later, which bytes produced a given number — a deconvolution database that has since been re-run under different parameters has a different checksum, and that is the only reliable way to notice that two registered experiments are not what they claim to be.

### Problems with no error message

These are the ones that cost the most time, because nothing tells you.

**A compound in the results does not link to the library.** Results are matched to library compounds by name, ignoring case and surrounding whitespace, and nothing else. An unmatched name is not treated as an error: the result is stored, it still ranks, it simply carries no structure, formula or mass shift. If a compound in the ranking shows no chemistry, the name in your experiment config does not match the name in your library.

**An experiment registers but contributes nothing to the ranking.** A protein-compound complex that produced no fit is still stored, deliberately — "we looked and it did not bind" is a campaign result, and dropping it would make the compound disappear from the ranking as though it had never been tested. Check the **Coverage** plots rather than assuming the registration failed.

**Kinetics constants come back empty after a unit change.** Everything is stored in SI — concentrations in molar, times in seconds, k_inact in 1/s, K_I in M, k_inact/K_I in 1/(M·s) — converted from whatever the run declared. If a run's units were missing or unrecognised, the values are stored **unscaled with the unit recorded as nothing**, which is honest; silently assuming molar would put a nanomolar K_I on the same axis as a molar one and rank your compounds backwards. Empty constants after a registration mean the run's unit labels were not where the conversion module expected them.

**A compound has no Structure drawing.** Only a compound imported from an SDF or MOL file has coordinates; one added by name or pasted as SMILES has none, and KiwiMS does not invent one. The Structure tab's picker lists only the compounds it can draw, so a short list there is the symptom.

**The warhead guess is wrong.** It is a regular expression over the SMILES string, not substructure matching, so it cannot see through ring closures or alternative atom orderings. Correct it under **Edit selected** on the Compounds tab; the mass shift is recomputed from the warhead you choose.

**The site list and the structure disagree on residue numbering.** The **Sites** table numbers residues by position in the sequence you supplied; a structure file numbers them however its author chose, and the two agree only by luck — a construct with a cleaved tag disagrees by a constant, a structure with disordered loops disagrees unevenly. The viewer therefore highlights residues by *chemistry*, never by position: tick Cysteine and you get every cysteine in the structure, which is a question both sides answer the same way. Do not expect the structure to highlight "Cys253" because the Sites table lists position 253.

The **Ligandability** tab is where the two are reconciled, and it is the only place both numbers appear side by side — `In structure` against `Position`. If you need to know what the file calls a residue the Sites table lists at 253, score the structure and read it off there.

**A planned plate shows bare numbers with no units.** The Plan panel is deliberately unit-agnostic: the plan is saved whether or not a unit was chosen, and if none was, only the bare number is known. The plate sheet then prints `500` rather than `500 nM`.

**The campaign panels go blank.** The file that was open has gone — moved, renamed, or the share went offline. The sidebar says `The campaign file is no longer there.`; the panels say nothing at all, because they refuse to draw rather than erroring one by one. Close the campaign and reopen it from its new location.

### Things that catch people out

- Error toasts vanish after six seconds and are almost never written to the session log. Only three campaign failures are logged at all, and all three are in the sidebar (campaign could not be opened, settings not applied on open, settings not stored on create). If you miss a red banner, repeat the action.
- Two different 'not a campaign file' messages exist and mean different things. 'This is not a KiwiMS campaign file: <file name>' means the file lacks the campaign tables. 'Not a KiwiMS campaign file: <full path>' means the tables are there but the schema_version row is missing, i.e. the file is damaged. The full path versus the bare file name is the only way to tell them apart.
- Removing an experiment has no confirmation dialog and cascades to every sample, binding point, kinetics fit and k_obs row it wrote. There is no undo in the application.
- The plate sheet download is the one action with no error guard: if there are no plates, 'There are no plates to print.' surfaces as a browser download failure rather than a toast.
- 'Apply to session' creates a settings profile named 'Campaign: <name>' and leaves it active after the campaign is closed. The session does not revert to the profile you were on before. This is the likely cause of a Conversion tab running under parameters you did not choose.
- A campaign file written by a newer build is refused outright and cannot be downgraded. Update every machine in the laboratory before any one of them starts creating campaigns on a newer format.
- WAL sidecars matter only after a crash. In normal use the -wal and -shm files are gone between operations because each operation closes its connection; but if KiwiMS was killed while writing, the -wal holds committed work and copying only the .kiwicamp loses it. Close the campaign (or quit) before copying, and if a -wal is present copy all three files together.
- Nothing refreshes a panel because a second copy of KiwiMS wrote to the same campaign. Each window redraws only when it writes. Two people on one campaign will see stale counts until they switch areas.
- Results are matched to library compounds by name alone (case- and whitespace-insensitive). An unmatched name is not an error: the result ranks but carries no chemistry. A compound in the ranking with no formula or mass shift means the config name does not match the library name.
- If a run's unit labels were missing or unrecognised, kinetics values are stored unscaled with the unit recorded as nothing, rather than being assumed molar. Empty constants after a registration point at the unit labels, not at the fit.
- 'Those compounds are already in the campaign.' is a warning, not a failure, and it means every single name you pasted was already there. Overlapping lists add only what is new.
- Compound names are unique per library, not per campaign; target, library and experiment names are unique per campaign. The same compound can therefore appear twice in a campaign under two libraries and will be matched to results by name regardless.
- The 3D viewer highlights residues by chemistry (every cysteine), never by the position numbers in the Sites table, because sequence numbering and structure numbering agree only by luck.
- The file picker for compound libraries does not offer .xlsm, .sd or .mol even though the reader understands them.
- There is no backup, export or 'save a copy' command anywhere in the Campaign module. Backing up is a file-manager job.


---

## 8. Known gaps

Collected from writing this manual: things the module does not do, or
does only partly. None is a bug in the sense of producing a wrong
number; each is a missing path a user will eventually look for.

**Getting started**

- Whether the campaign's -wal and -shm sidecar files can be left behind on disk in practice. The file is created with PRAGMA journal_mode=WAL (campaign_db.R) and connections are closed after each operation, which normally checkpoints and removes them, but I did not verify this on a running installation, so I did not give guidance about which files to copy when archiving a campaign.
- The exact size and growth behaviour of a campaign file. Nothing in the source states it and I did not measure one.
- Whether the file dialog opens in a sensible starting folder. folder_picker accepts an initial_dir argument but the campaign sidebar passes none, so the dialog's start location is whatever Windows chooses. I did not test what that is in practice.
- Keyboard shortcuts for any of the file actions. I found none in the source and did not claim any exist.
- Whether the 'status' column on the campaign row (created as 'planning') is ever changed from the UI. I did not trace writes to it outside creation, so I describe it only as what is stored at creation.
- The campaign's 'description' and 'notes' columns exist in the schema but the New-campaign dialog does not offer them; I did not trace whether any other screen writes them, so I have not told the reader how to fill them in.
- Whether two KiwiMS windows writing to the same campaign at once is genuinely safe beyond the five-second busy timeout. The source comment says a second window may read while one writes; I did not verify concurrent writing and have not recommended it.

**Targets and structure**

- Whether the Sites table's 'Selected' column can ever read 'yes' — I found no code anywhere in app/ that sets target_residue.selected to 1, so I describe it as always blank rather than documenting a way to flag a site.
- Whether a target can be removed at all. I found no DELETE FROM target and no UPDATE target in the codebase; I did not investigate whether deleting the campaign file or editing the SQLite file by hand is an endorsed route, so I did not suggest one.
- Whether the 'That structure could not be drawn:' toast has ever been seen in practice. The handler exists (campaign_main.R) and NGLVieweR's JS does emit <id>_error (htmlwidgets/NGLVieweR.js:397), but I did not run the app to confirm the round trip.
- The exact wording NGL appends after 'That structure could not be drawn:' — it is the viewer's own exception message, which I did not enumerate.
- The chain column in target_residue is always NA for sequence-derived rows; I do not know whether any planned feature populates it, so I describe the Sites table without mentioning chains.
- Whether the campaign viewer's residue highlight is affected by alternate conformations or by HETATM residues named CYS etc. in ligands — the selection string is purely 'CYS or LYS ...' and I did not test NGL's behaviour on such files.
- Whether the 20 MB cap is ever reached before Shiny's own upload limit. conversion_main.R sets shiny.maxRequestSize to roughly 10 GB when that module's server starts, which happens at app start, so the 20 MB check should be the binding one — but I did not verify the module start order at runtime.

**The compound library**

- No column-mapping editor exists in the UI, despite guess_column_map() being exported and the help text implying one. I described the preview as the only check rather than inventing a mapping screen, but I could not tell whether an editor is planned or was removed.
- No way to set or correct a warhead, or to type a mass shift, after import — yet the issue message says "choose one to get a mass shift" and campaign_chem.R says a wrong guess "costs one click" in the compound table. I wrote the limitation as it stands; I did not look outside app/logic and app/view for an editor, so one could in principle live elsewhere.
- No delete or edit path for a library or an individual compound anywhere in app/logic (the only DELETE FROM statements in the campaign code are in campaign_register.R, for experiments). I state re-import under a new name as the remedy, but I may have missed a route via a different module or by editing the .kiwicamp SQLite file directly.
- How delta_mass_monoiso reaches an actual analysis: I could only trace it to the Compounds table and the printed plate work sheet. I found no code that writes it into a conversion/deconvolution experiment configuration. I wrote it as a manual transcription step; if an automatic export exists I did not find it.
- inchikey, stock_unit, lot, purity and notes are mapped and stored but I found no screen in the campaign module that displays them, so I did not promise the reader they would see them anywhere.
- I did not verify the behaviour of the .smi reader or the Excel reader by running them; those two are described from the source only. The CSV, SDF, formula-parser, warhead and delta behaviours described here were each executed against the real functions.
- Whether the Shiny fileInput accept list actually prevents selecting .xlsm/.mol/.sd on this platform — the reader handles them, the picker does not list them, and I did not test the dialog.
- warhead residue assignments (the 'Residues' column) are stored only in the catalogue in campaign_chem.R; I found no code that uses them to filter or match target residues, so I presented them as reference information only.

**Plate planning and bench sheets**

- Whether any code outside KiwiMS_App/app (migrations, reporting, tests fixtures, or the installer) ever sets plate.status to 'done' or links an experiment to a plate. I grepped app/ only and found no UPDATE plate statement at all.
- Whether the plate columns barcode, planned_date and notes are ever written by anything. The planner leaves all three empty and I found no other writer, but I did not trace every module.
- Whether the numericInput max of 8 on Replicates is actually enforced for a typed (as opposed to spinner-clicked) value — Shiny's numericInput max is advisory in some browsers. The planner itself only clamps the lower bound to 1.
- Where the downloaded plate-sheet file lands on the user's machine: that is the browser's download setting and is not determined by the source.
- Whether the control set (two vehicle, one positive, one blank) can be changed anywhere. plan_plates() takes a `controls` argument, but the Plan area never passes one and I found no UI that does.
- There is no per-well editing, no drag-and-drop rearranging and no randomisation of well positions in the Plan area; I looked for them and found nothing, so the chapter does not mention them.
- The chapter does not describe how a saved plate is later matched to a run, because I found no code path that does so from the Plan or Register areas.

**Experiments and results**

- Whether the Potency and Coverage plots can be downloaded as images. The plots are rendered with plotly, which has its own modebar camera button by default, but I did not find a KiwiMS download handler for campaign plots (app/logic/plot_download.R was not read in full) and the modebar configuration for these outputs is not set in campaign_plots.R.
- The campaign plot functions take a `theme` argument with light and dark palettes, but the Results outputs call them without one (app/view/campaign_main.R), so they always render with the light palette. I could not find an application-wide dark-mode toggle, so I do not know whether this ever shows.
- The exact statistical definition of the stored bootstrap confidence interval on kinact/KI (percentile versus another method) comes from the conversion module's kinetics fit; I read where it is stored and scaled but did not trace the interval construction, so the chapter does not describe it.
- Whether the Experiments table's row selection and the Remove selected button behave correctly after the user sorts the table by clicking a column header. The code maps the selected row index onto a fresh query ordered by experiment_id DESC (app/view/campaign_main.R); DT normally returns data indices rather than display indices, so this should be right, but I did not test it.
- What the `stoichiometry` column of result_binding is for. It is created in the schema and always written as NA by the summariser (app/logic/campaign_register.R), and nothing in the Results area reads it.
- Whether any part of the interface shows the per-concentration k_obs values that registration stores in result_kobs. I found no Results tab that reads that table.
- Whether registering the same analysis twice under two different names is detectable in the interface. The database only enforces unique names, and the duplicate would be counted twice in every median.

**Settings and profiles**

- Whether there is any screen that displays a registered experiment's stored peak_tolerance, max_multiples or hit_preference. I grepped the campaign views, campaign_db.R, campaign_register.R and the report modules and found only the INSERT; the Experiments table's SELECT does not include them. If a report template surfaces them I did not find it.
- Why experiment.settings_json exists if nothing writes it. It may be intended for an importer or a future per-experiment snapshot; I state only that the UI leaves it empty.
- I did not trace every field of save_settings_fields() in app/main.R to the end, so I cannot guarantee that every one of the twenty-four settings is writable from the Settings dialog. The three conversion parameters, the deconvolution numerics and the kinetics fields are; I did not individually confirm the elution window, keep-raw-output and input-folder write paths.
- Whether a campaign's name can ever change after creation. I found no UPDATE of the campaign name, so the "Campaign: <name>" profile name should be stable, but I did not exhaustively check the import or repair paths.
- Whether anything clears the Campaign: profile when a campaign is closed. I found no such code, so I state that it persists, but I did not read the session-restore path (app/logic/session_restore.R) to see whether it touches the active profile.
- Exact behaviour of the drift comparison when the campaign stores a numeric written in a different precision to the sidebar value. The comparison is a character comparison of the two values, which is tolerant in the ordinary cases I checked but I did not test a pathological one.
- Whether the Settings area is reachable at all for a campaign file that exists but has been moved or deleted while open; the sidebar shows "The campaign file is no longer there." but I did not confirm what the Settings panel does in that state.

**Reference and troubleshooting**

- The exact wording of SQLite's own lock error, as shown verbatim in a red toast when two copies of KiwiMS collide on a write. It comes from RSQLite, not from any campaign source file, so I did not quote it.
- That SQLite checkpoints and deletes the -wal and -shm files on the last clean connection close is standard SQLite behaviour, not something asserted anywhere in the campaign code. No explicit wal_checkpoint or journal_size_limit pragma is issued by KiwiMS. I wrote it hedged ('normally') for that reason.
- I did not verify behaviour of a campaign file opened read-only from a write-protected folder or share. A WAL database normally needs to create a -shm file to be read at all, which could make such a campaign unopenable, but nothing in the source addresses it and I did not test it.
- Whether a campaign on an SMB network share actually misbehaves was not tested; the warning in the chapter is a general SQLite caution, not an observed KiwiMS failure.
- The contents of the in-app help pages (campaign_help in help_pages.R) were not read in detail, so I cannot say whether any of the sentences in this chapter duplicate or contradict them.
- I did not establish what the user settings store does when apply_campaign_settings fails, beyond that the error is caught and surfaced; the failure modes live in user_settings.R, which I did not read.
- There is no visible way in the module to edit the per-plate control wells, change the plate format of a saved plate, or delete a planned plate. I found no such code, but absence is harder to prove than presence, so I have not written 'you cannot' into the prose for any of these except where the interface clearly offers nothing.
- The precise text the 3D viewer appends after 'That structure could not be drawn:' varies with the parse failure and comes from the bundled NGL engine. I did not enumerate the possible messages.
