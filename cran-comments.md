## Submission: topics 1.0.1

This release removes the dependency on 'textmineR'.

CRAN notified us on 2026-10-01 that 'float' would be archived, together with
its strong reverse dependencies. 'topics' depended on 'float' only through the
chain textmineR -> text2vec -> rsparse -> float. 'float' has since been fixed,
but this update removes that chain so that 'topics' (and 'text', which imports
it) no longer depends on it.

Changes:
* 'textmineR' is removed from Imports. Document-term matrices are now built
  with 'quanteda', which was already imported, and the two small helpers
  previously used from 'textmineR' are implemented within 'topics'
  (code adapted from 'textmineR', MIT license, with attribution in
  Authors@R).
* No new dependencies are added.
* Results are unchanged: document-term matrices and model outputs are
  identical to the previous version on the package's example data.
* topicsTutorialData() now downloads a different tutorial dataset
  (Hippocorpus, from Microsoft); 'httr' and 'arrow' are no longer suggested.

## Test environments

<!-- Replace with the environments you actually checked on. -->
* local: macOS, R 4.x.x
* win-builder: R-devel

## R CMD check results

<!-- Replace with the results from devtools::check() / check_win_devel(). -->
0 errors | 0 warnings | 0 notes

## Reverse dependencies

'text' imports 'topics'. It needs no changes, and with this release it no
longer depends on 'float' through 'topics'.
