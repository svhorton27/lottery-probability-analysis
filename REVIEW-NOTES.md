# Review notes

The headline counts and correlations were previously independently reproduced in Python. Full R execution and Power BI refresh were not performed in this environment. The PBIX archive contains a report layout, data model and a Deneb custom visual; archive integrity is checked, not report functionality.

Portfolio copies remove hard-coded working directories and use `../data` relative to `analysis/`. Original PBIX is unchanged. The two R preparation workflows have overlapping output filenames and differing schemas; run separately when comparing results. Historical rules and bonus-ball checks in the longer R script have not been independently audited. The 35% repeat statistic is for Mega Millions and Powerball, not all three games. Raw snapshots are omitted pending redistribution review.

Before publishing the PBIX, inspect Power Query data source paths and metadata for any private local information and confirm permissions to redistribute the report and embedded public data.
