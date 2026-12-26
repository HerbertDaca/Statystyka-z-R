# Updating the existing GitHub repository

Do not create a replacement repository; the old commit dates and original contribution are valuable. This archive is a proposed update only; nothing has been published.

1. Extract the ZIP and upload its contents into the existing repository, retaining directories. The seven original scripts are byte-identical.
2. Check that the hidden files `.gitignore` and `.github/workflows/tests.yml` actually arrived. Browser upload may omit dotfiles; add them separately if necessary.
3. Important: browser upload does NOT delete previously tracked files. Review and remove from the current branch (ordinary commit) the old `.Rproj.user/`, `.Rhistory`, `.RData`, `Dane (tymczasowe)-20241112/`, `drzewa_decyzyjne/play_tennis_dataset.csv` and `Rplot.png` if redistribution is not authorized. Keep a private local backup and verify actual tracked paths before deleting. A .gitignore does not untrack files.
4. Commit message: `Modernize ID3 and add reproducible R benchmark`.
5. Check the Actions tab. The workflow runs regression tests and the full 3-model benchmark, verifies 450 predictions and uploads the fresh results. CI has been prepared, but not run remotely yet.
6. Confirm the README renders both plots and the history note. Do not claim that the 2024 code included the 2026 evaluation.
7. Consider a release (e.g. v2.0.0) after CI passes. Do not replace the original commit history.
