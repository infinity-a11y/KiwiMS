<img src="KiwiMS_App/resources/KiwiMS.png" align="right" width="20%"/>

KiwiMS is an open-source desktop app that turns intact-protein mass spectrometry into covalent target-engagement data — automating charge deconvolution, adduct and stoichiometry assignment, occupancy, and kinetics for targeted covalent inhibitor (TCI) screening, no scripting required.
Built on UniDec, it processes whole microplates in parallel and outputs interactive plots and shareable reports — taking you from raw output files to ranked covalent binders in one workflow.

![Windows](https://img.shields.io/badge/Windows-339033?style=flat&logo=windows&logoColor=white) [![Version](https://img.shields.io/badge/Version-0.8.2-1-E8CB98)](https://github.com/infinity-a11y/KiwiMS/releases/tag/0.8.2-1) [![License: GPLv3](https://img.shields.io/badge/License-GPLv3-659DA3.svg)](https://www.gnu.org/licenses/gpl-3.0) [![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.16575976.svg)](https://doi.org/10.5281/zenodo.16575976)
<br><br>
<table style="border: none; border-collapse: collapse;">
  <tr>
    <td style="border: none; vertical-align: middle;"><img src="KiwiMS_App/resources/hfu_logo.webp" width="300"/></td>
    <td style="border: none; vertical-align: middle;"><img src="KiwiMS_App/resources/bmftr_logo.webp" width="300"/></td>
  </tr>
</table>
Developed at Furtwangen University. Funded by Federal Ministry of Research, Technologies and Space.

<br><br>
## Documentation
- [How an analysis becomes part of a campaign](docs/campaign-data-flow.md) — what a `.kiwicamp` file holds, how a finished run is merged into it, and what is recorded for reproducibility
<br><br>
## Reporting a problem
**Help** in the navigation bar creates a support package: one ZIP file to send along with your report. KiwiMS never sends it by itself. It contains

- the logs of the session you choose, of the launcher and of the last installation. They name files, folders with their full path, and samples, and can name proteins and compounds
- the versions of KiwiMS, Windows, R and its packages, the browser, the time zone and the installation folder
- the KiwiMS settings of every profile, with default folders, and the base UniDec configuration if one is set

Your Windows account name, computer name and domain are replaced by placeholders, and the author name for reports is left out. A name within another word is not recognised, so look through the files before you send them; all are plain text. Declaration tables, results and measurements are not included. If KiwiMS does not start at all, its window names a ZIP file with the logs of that start and of the installation, masked the same way.

Logs older than 90 days, or beyond 500 MB in total, are deleted when KiwiMS starts.
<br><br>
## Current Version
<b>KiwiMS 0.8.2-1</b> <br> <https://github.com/infinity-a11y/KiwiMS/releases/tag/0.8.2-1>
<br><br>
## Citation
Please cite both **KiwiMS** and **UniDec** if you used this software in your work.
<br><br>
Marian Freisleben. (2026). infinity-a11y/KiwiMS: KiwiMS 0.8.2-1. Zenodo. DOI: https://doi.org/10.5281/zenodo.16575976
```    
@software{marian_freisleben_2026_16575976,
  author       = {Marian Freisleben},
  title        = {infinity-a11y/KiwiMS: KiwiMS 0.8.2-1},
  month        = dec,
  year         = 2026,
  publisher    = {Zenodo},
  version      = {0.8.2-1},
  doi          = {10.5281/zenodo.16575976},
  url          = {https://doi.org/10.5281/zenodo.16575976},
}
```
<br>
Marty, M. T.; Baldwin, A. J.; Marklund, E. G.; Hochberg, G. K.; Benesch, J. L.; Robinson, C. V. Bayesian deconvolution of mass and ion mobility spectra: from binary interactions to polydisperse ensembles. Analytical chemistry 2015, 87 (8), 4370– 6. DOI: https://doi.org/10.1021/acs.analchem.5b00140

```
@article{marty_bayesian_2015,
	title = {Bayesian {Deconvolution} of {Mass} and {Ion} {Mobility} {Spectra}: {From} {Binary} {Interactions} to {Polydisperse} {Ensembles}},
	volume = {87},
	issn = {0003-2700},
	shorttitle = {Bayesian {Deconvolution} of {Mass} and {Ion} {Mobility} {Spectra}},
	url = {https://doi.org/10.1021/acs.analchem.5b00140},
	doi = {10.1021/acs.analchem.5b00140},
	abstract = {Interpretation of mass spectra is challenging because they report a ratio of two physical quantities, mass and charge, which may each have multiple components that overlap in m/z. Previous approaches to disentangling the two have focused on peak assignment or fitting. However, the former struggle with complex spectra, and the latter are generally computationally intensive and may require substantial manual intervention. We propose a new data analysis approach that employs a Bayesian framework to separate the mass and charge dimensions. On the basis of this approach, we developed UniDec (Universal Deconvolution), software that provides a rapid, robust, and flexible deconvolution of mass spectra and ion mobility-mass spectra with minimal user intervention. Incorporation of the charge-state distribution in the Bayesian prior probabilities provides separation of the m/z spectrum into its physical mass and charge components. We have evaluated our approach using systems of increasing complexity, enabling us to deduce lipid binding to membrane proteins, to probe the dynamics of subunit exchange reactions, and to characterize polydispersity in both protein assemblies and lipoprotein Nanodiscs. The general utility of our approach will greatly facilitate analysis of ion mobility and mass spectra.},
	number = {8},
	urldate = {2026-02-12},
	journal = {Analytical Chemistry},
	publisher = {American Chemical Society},
	author = {Marty, Michael T. and Baldwin, Andrew J. and Marklund, Erik G. and Hochberg, Georg K. A. and Benesch, Justin L. P. and Robinson, Carol V.},
	month = apr,
	year = {2015},
	pages = {4370--4376}
}
```
