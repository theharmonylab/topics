## Submission: topics 1.0.1

This release removes the dependency on 'textmineR'.

CRAN notified us on 2026-10-01 that 'float' would be archived on 2026-10-21,
together with its strong reverse dependencies. 'topics' depended on 'float'
only through the chain textmineR -> text2vec -> rsparse -> float.

<!-- Keep ONE of the two sentences below and delete the other. -->
'topics' was archived on CRAN as a consequence; this submission fixes the
reason for the archival.
'topics' is currently on CRAN; this update removes its exposure to the
archived 'float'.

Changes:
* 'textmineR' is removed from Imports. Document-term matrices are now built
  with 'quanteda', which was already imported, and the two small helpers
  previously used from 'textmineR' are implemented within 'topics'
  (code adapted from 'textmineR', MIT license, with attribution in
  Authors@R).
* No new dependencies are added.
* Results are unchanged: document-term matrices and model outputs are
  identical to the previous version on the package's example data.

## Test environments

<!-- Replace with the environments you actually checked on. -->
* local: macOS, R 4.x.x
* win-builder: R-devel

## R CMD check results

<!-- Replace with the results from devtools::check() / check_win_devel(). -->
0 errors | 0 warnings | 1 note

* This is an update / resubmission of an archived package (version 1.0.1).

## Reverse dependencies

'text' imports 'topics'. It needs no changes, and with this release it no
longer depends on 'float' through 'topics'.
