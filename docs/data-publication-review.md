# Data publication review

## Scope and findings

This is a technical inventory and risk review of the supplied archive, not a legal determination or an exhaustive security audit.

| Item | Observed content | Recommendation |
| --- | --- | --- |
| DaneR.csv | 4,560 rows, 2004–2015, county/regional codes and names, population, unemployment, enterprises and other regional aggregate variables. | Exclude until original source, upstream terms and any required attribution are verified. |
| PracR.csv | 6,460 rows, 2005–2021, geographic code and name, year, sector employment totals. | Same. |
| DaneR.txt / PracR.txt / XLS versions | Alternate files with the same base names; individual XLS cells and metadata were not independently audited. | Exclude pending review. |
| Opis zmiennych_AKTUAL.txt | Explicitly labels variables as GUS county-level data; no precise source URL, original release or redistribution terms identified in the archive. | Do not assume that source attribution alone authorizes publication. |
| play_tennis_dataset.csv | 14 categorical example observations, no apparent personal fields; source and redistribution terms not documented. | Exclude from the proposed update; historical original script remains. Use synthetic example and Iris instead. |
| .Rhistory | Local file paths; basic text scan found no email or obvious password/API-key assignment patterns. This scan does not guarantee absence of sensitive material. | Exclude. |
| .RData | Loaded into a separate R environment for metadata inspection. Contains 14-row training data, 150-row Iris transforms, functions, a tree object and RNG state. A full embedded-object/security audit was not performed. | Exclude; it is unnecessary for reproducibility. |
| .Rproj.user/ | RStudio local metadata/IDE state (40 archive entries including directories). | Exclude. |
| Rplot.png | Historical plot; provenance not separately checked. | Exclude. |
| Original R scripts | Local filesystem paths (including a Windows account-directory name), Polish coursework comments. No new copies of datasets needed. | Keep unchanged to preserve authorship; author should decide whether path redaction in public HEAD is appropriate. Original Git history can retain those paths. |

The two CSV headers and variable descriptions suggest aggregated public-statistics tables rather than records about individual people. No name-of-person/contact fields were apparent from the schemas. This is not a guarantee of anonymity, licensing or exact provenance. The data were not traced to a particular GUS release and no redistribution permission has been established. The original archive is retained privately, unchanged.

## Before publishing

- Identify the actual source for each dataset (e.g. original GUS download, course-provided extract or third-party dataset), its version, conditions and attribution requirements.
- If the course supplied a transformed data extract, check the rights in that extract as well as the upstream source.
- Do not upload the omitted files in this update. If they are already publicly tracked, remove them from the current branch if permission is uncertain; a normal commit does not erase older public copies.
- If actual confidential information or secrets are discovered in historical commits, merely removing files from HEAD is insufficient. Determine whether a carefully considered history rewrite or other remediation is necessary; do not rewrite history automatically.
- The built-in Iris benchmark requires no separately supplied regional data. The results contain only species labels, fold IDs and predictions, not the regional datasets.
