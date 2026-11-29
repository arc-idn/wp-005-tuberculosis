# Tuberculosis in Indonesia’s National Health Insurance, 2015-2024

ARC Working Paper No. 5, version 1 (29 November 2026). ARC Research Center, Infectious Disease. ARC Working Papers, Volume 1, Issue 2 (Disease in JKN claims, 2015 to 2024).

- Paper page: https://arcinstitute.or.id/working-papers/5/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-005-tuberculosis/releases/tag/v1) (ARC-WP-005-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Indonesia has one of the world’s largest tuberculosis (TB) burdens. The World Health Organization (WHO) estimated 1.08 million new cases in 2024, of which 839,018 were notified to the national programme (World Health Organization, 2026). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), pays for hospital care and primary-care capitation around TB treatment. Little is known from JKN claims about the number of people with TB served by the scheme, patient characteristics, care use, span of contact, care costs and equality of use. The study described TB in JKN claims from 2015 to 2024. Six research questions covered the population served, service use, continuity of contact, drug resistance, HIV, comorbidity and death in hospital, cost, and inequality.

<details><summary>Abstract</summary>

Background. Indonesia has one of the world’s largest tuberculosis (TB) burdens. The World Health Organization (WHO) estimated 1.08 million new cases in 2024, of which 839,018 were notified to the national programme (World Health Organization, 2026). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), pays for hospital care and primary-care capitation around TB treatment. Little is known from JKN claims about the number of people with TB served by the scheme, patient characteristics, care use, span of contact, care costs and equality of use. The study described TB in JKN claims from 2015 to 2024. Six research questions covered the population served, service use, continuity of contact, drug resistance, HIV, comorbidity and death in hospital, cost, and inequality.

Methods. The study weighted two samples of the BPJS Kesehatan Sample Data to produce national projections. A case in the thematic TB cohort file is a patient with at least one claim coded ICD-10 A15 to A19 in primary care or hospital records. The cohort file contains 118,220 patients and 944,620 visits. Trends over time and rates per member come from the regular 1% sample because the cohort file is a draw seeded in 2019. The analysis described patients, forms of TB, use of primary and hospital care, and span of contact as a proxy for continuity of treatment. The analysis also described the resistance marker, HIV code, conditions recorded in hospital claims for 109,850 patients and death in hospital. The analysis described hospital cost based on the verified amount and inequality by membership segment, province and island. Inequality measures included a representation index, a chi-square test and a concentration index. The analysis tested the framework hypotheses descriptively.

Findings. The cohort file projects 937,394 patients served from 2015 to 2024. In the regular sample, the weighted number of patients with a TB-coded hospital claim fell from 658,263 in 2019 to 419,366 in 2021, then reached 711,765 in 2024. Men account for 55.2% of patients. Median age at the first TB claim is 39 years. Children account for 23.0% of patients, and 62.5% of patients live in Java. Among patients, 56.1% used both primary care and hospital care, and 35.3% were hospitalised at least once. The median span from first to last TB claim is 102 days. Of eligible patients, 46.6% show contact of six months or more, and 30.9% disengage early. Claims record a resistance marker for 0.39% of the cohort and an HIV code for 1.55%. Among patients with a hospital claim, claims record chronic obstructive pulmonary disease or asthma for 26.5% and diabetes for 11.9%. In-hospital case fatality is 20.6% for meningeal TB and 12.7% for miliary TB. The verified amount of TB hospital claims totals IDR 4,016.7 billion from 2015 to 2024. Inpatient episodes make up 72.7% of the verified amount, and the most expensive 10% of patients account for 47.4%. The cumulative served rate is 28.3 per 1,000 members among informal self-paying members and 9.9 among centrally subsidised members (concentration index 0.142). The provincial served rate ranges from 479 per 100,000 in Bali to 2,463 in DKI Jakarta.

Interpretation. JKN claims describe a large, unequally distributed population with TB and document hospital use. Claims cannot show whether treatment succeeded. Claims record contact with services that file claims. A patient who takes first-line drugs from the national programme without a claim appears in claims like a patient who stopped. The span of contact therefore understates treatment duration. The span of contact cannot be compared with the programme figure of 85.6% treated successfully. Recorded drug resistance, HIV, comorbidity and deaths are lower bounds. The cost is hospital cost only, excluding the programme drugs, and the served rate mixes need and access. Linking programme notification and dispensing records to claims, and adding annual member counts by province, would allow monitoring of treatment duration, outcome and equity of access.

Keywords: tuberculosis; national health insurance; claims data; service utilisation; continuity of care; drug resistance; health inequality; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `tb_jkn_report_EN.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R` point to the code it runs. |
| `code/` | The analysis code (24 scripts in R, Python, SQL, with the style files of the render; 28 files in all). |
| `outputs/` | 6 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 49 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`DBI`, `RPostgres`, `bit64`, `data.table`, `dplyr`, `forcats`, `ggplot2`, `gt`, `jsonlite`, `knitr`, `lubridate`, `patchwork`, `ragg`, `rmapshaper`, `scales`, `sf`, `stringr`, `survival`, `svglite`, `tibble`, `tidyr`, `writexl`); Python 3 with the modules the scripts import (`arc_deck`, `matplotlib`, `numpy`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values; `ARC_DATAVERSE` points to the folder that holds the data files.
4. If you work from a PostgreSQL copy of the sample, run the extraction scripts first; they read the connection settings from the `BPJS_DB_*` variables: `code/main_paper_reguler/tb_reguler_engine.R`.
5. The render reads intermediate files written by the analysis steps (`hh_km.rds`, `tb_reguler_aggregates.rds`); these hold results computed from individual records and are not in the repository, so they are rebuilt from the data by the code.
6. Render the paper from the `paper/` folder: `cd paper && quarto render tb_jkn_report_EN.qmd`. The header comment of `tb_jkn_report_EN.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
7. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

## Disclosure control in the code

No count of people, claims, episodes or deaths under 10 may reach the paper, and the code enforces the rule each time
the paper is rendered, not only in this version:

- `code/R/sdc.R` is sourced by the number register: a registered count of 1 to 9 prints as "fewer than 10" in the text
  (numbers that are not counts of people, such as medians of days or numbers of checks, are listed in `SDC_KEEP`), and
  `sdc_fold()` folds the categories of a bar chart that hold fewer than 10 into a larger category;
- `paper/disclosure/gate.py` runs after every render (post-render step in `paper/_quarto.yml`). In every table it
  writes a count under 10 as `<10`, a value computed from it as `n<10`, and a further cell as `withheld` where a total
  or another printed number would reveal the hidden count by subtraction; it then stops the render with an error when a
  count under 10 is still written in the text or in a figure label. The phrases it accepts (proportions, category labels,
  definitions) are listed in `paper/disclosure/allow.json`;
- `.github/workflows/disclosure.yml` runs the same gate on every push and pull request (`gate.py --tree .`).

The gate needs Python 3 with `beautifulsoup4` (`pip install -r paper/disclosure/requirements.txt`).

## Disclosure check of the tables

Every table of the analysis was checked before it entered `outputs/`, and anything the check could not verify was left out. A table is kept only when it holds aggregates, with no row-level or person-level column; when every row that carries a number also carries the raw number of people it describes and that number is 10 or more; when every count cell is 10 or more; when no share implies a group of fewer than 10 people; and when no cell can be recovered by subtracting it from a total or from another published number of the paper or of another table.

<details><summary>Tables in outputs/ (6)</summary>

- `outputs/tables/cohort-year_fig1.csv`
- `outputs/tables/duration_fig1.csv`
- `outputs/tables/framework_fig1.csv`
- `outputs/tables/tbhiv.csv`
- `outputs/tables/trend-cohort.csv`
- `outputs/tables/visit-rate.csv`

</details>

<details><summary>Tables available on request under the data owner's terms (49)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `main_paper_reguler/outputs/A1_tb_tahun_per100k.csv`
- `main_paper_reguler/outputs/A3_kabupaten_top20.csv`
- `_numbers.csv`
- `tables/cbg.csv`
- `tables/cfr_fig1.csv`
- `tables/changed-figures.csv`
- `tables/characteristics.csv`
- `tables/chisq.csv`
- `tables/ci.csv`
- `tables/claimed-verified.csv`
- `tables/cohort-flow.csv`
- `tables/cohort-year_fig2.csv`
- `tables/comocount_fig1.csv`
- `tables/comorbid_fig1.csv`
- `tables/completion-seg.csv`
- `tables/completion_fig1.csv`
- `tables/cost-group.csv`
- `tables/cost-mdr.csv`
- `tables/cost-split.csv`
- `tables/cost-year_fig1.csv`
- `tables/coverage.csv`
- `tables/design.csv`
- `tables/district-top.csv`
- `tables/emergency.csv`
- `tables/equity-use.csv`
- `tables/gap.csv`
- `tables/island_fig1.csv`
- `tables/los-class.csv`
- `tables/los.csv`
- `tables/mf-geo.csv`
- `tables/mfprov_fig1.csv`
- `tables/mortality.csv`
- `tables/pareto.csv`
- `tables/prov-map_fig1.csv`
- `tables/prov-top.csv`
- `tables/pyramid_fig1.csv`
- `tables/rate-prov_fig1.csv`
- `tables/referrer.csv`
- `tables/refgeo_fig1.csv`
- `tables/refrate_fig1.csv`
- `tables/repr_fig1.csv`
- `tables/resistance.csv`
- `tables/ses_fig1.csv`
- `tables/strata.csv`
- `tables/strata_fig1.csv`
- `tables/tb-vs-other_fig1.csv`
- `tables/trend-reg.csv`
- `tables/trend-samples_fig1.csv`
- `tables/util_fig1.csv`

</details>

## How to cite

ARC Research Center, Infectious Disease (2026). *Tuberculosis in Indonesia’s National Health Insurance, 2015-2024* (ARC Working Paper No. 5, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/5/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
