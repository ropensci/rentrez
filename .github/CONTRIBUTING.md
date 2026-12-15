# Contributing to rentrez

Contributions are welcome, from a bug report or an idea to a pull request.

## Issues

Open an [issue](https://github.com/ropensci/rentrez/issues/new/choose) for a
bug, an idea or feature request, or a question about using rentrez. Bug
reports and ideas each have a template, and anything else can go in a blank
issue. A question answered in an issue helps the next person who has it.

For a larger change, open an issue before you write the code, so the approach
can be settled.

## Scope

rentrez is a general-purpose wrapper for the NCBI's EUtils API. Functions that
use rentrez for a more specific task belong in other packages, existing or new.

## Pull requests

1. Fork this repository to your GitHub account and clone your fork.
2. Add this repository as `upstream` with
   `git remote add upstream https://github.com/ropensci/rentrez.git`, and pull
   from it before you start.
3. Make your change on a new branch from `master`.
4. Push the branch to your fork and open a pull request against `master`.

The pull request template lists what a pull request needs:

- The title starts with a conventional-commit prefix such as `fix:`, `feat:`
  or `docs:`. A check on every pull request enforces it.
- A change in behaviour comes with a test. A test file that calls NCBI starts
  with `skip_on_cran()`, and its calls go through the helpers in
  `tests/testthat/helper-ncbi.R`, so an NCBI outage skips the test while a
  real bug still fails.
- An NCBI API key never goes into an issue or a pull request. rentrez reads it
  from the `ENTREZ_KEY` environment variable.

Contributors are credited in `NEWS.md` when their change is released.

## Contact

For anything that does not fit an issue, write to the maintainer, Samuel
Bharti, at [samuelbharti.io@gmail.com](mailto:samuelbharti.io@gmail.com).

## Code of conduct

Please note that this package is released with a [Contributor Code of
Conduct](https://ropensci.org/code-of-conduct/). By contributing to this
project, you agree to abide by its terms.
