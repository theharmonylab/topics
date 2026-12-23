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

* local: macOS 27.0.1 (arm64), R 4.5.2
<!-- TODO: not run yet. Run devtools::check_win_devel(), then uncomment:
* win-builder: R-devel
-->

## R CMD check results

0 errors | 0 warnings | 3 notes

* checking CRAN incoming feasibility: four preprint URLs on osf.io redirect to
  www.psyarxiv.org. The links work (status 200).
* checking for future file timestamps: "unable to verify current time". This is
  specific to the local check environment.
* checking HTML version of manual: HTML validation was skipped because the local
  version of HTML Tidy is too old.

## Reverse dependencies

'text' imports 'topics'. It needs no changes, and with this release it no
longer depends on 'float' through 'topics'.
