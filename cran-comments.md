This is the first CRAN submission of addr, version 2.1.0.

Incoming Windows S7 compatibility follow-up (2026-11-19)

The 2026-11-19 incoming pretest reported two Windows ERRORs (examples and
tests), both originating in the address component constructors:
https://win-builder.r-project.org/incoming_pretest/addr_2.1.0_20261119_025344/
Debian reported only the expected "New submission" NOTE.

The Windows error was a missing `_parent` argument in S7::new_object(). It
was reproduced locally with upstream S7 0.2.2.9000, revision
420abb36fdb5308dc465fa380c5e960ea70faefc. That interface renames `.parent`
to `_parent` and validates that the supplied parent is an instance of the
parent class. All three address component constructors now pass addr_part()
positionally. This works with both released and development S7 without
pinning a dependency or branching on its version.

A regression test verifies that component constructors return parent
instances rather than class functions. A Windows R-devel/S7-development
configuration was added alongside the existing released-S7 platform matrix.

The same freshly built source archive passed R CMD check --as-cran
--no-manual on macOS arm64, R 4.6.2, separately with released S7 0.2.2 and
the pinned development revision above. Each check had 0 errors, 0 warnings,
and only "New submission". Ordinary and --run-donttest examples passed;
each test run had 866 passing expectations and 4 skips (the unavailable
optional Arrow interface and the 3 opt-in live-download tests). Real mirai
workers ran. PDF/HTML manuals were not rechecked in these --no-manual runs.
The new Windows CI configuration has not yet run for this change.

Documentation and session-state follow-up (2026-11-18)

- Added the missing return-value documentation for as_addr(), describing its
  S7 addr class, output length, standardized address meaning, and typed number,
  street, and place components. All 44 public exports have a value section in
  their help topics. Documentation was regenerated from the roxygen sources.
- Reviewed all 11 former \dontrun blocks. Fast local manifest examples now run
  normally. County download examples and installed-dataset queries use
  \donttest with guards for suggested packages. The roughly 7.6 GB NAD install
  recipe is now help text; its runnable example uses packaged data. Geocoding
  examples install only one county and disable further installs and expanded
  ZIP searches.
- Examples restore R_USER_DATA_DIR and the working directory and remove their
  temporary data. Parallel geocoding cleans up workers on error and preserves
  workers already configured by the caller. The bulk bake_taf.R script now
  restores all three changed options on both success and error; its existing
  working-directory cleanup is retained.

A fresh source archive passed R CMD check --as-cran on macOS arm64, R 4.6.2,
with 0 errors, 0 warnings, and only the expected "New submission" NOTE. Both
ordinary examples and --run-donttest examples passed; the newly unwrapped
manifest example took 0.003 seconds. All 865 test expectations passed with
3 opt-in live-download skips; tests took 11.3 seconds. PDF and HTML manuals
passed, with HTML Tidy 5.8.0 and checkbashisms available.

Separate live runs of all five county download examples passed without
warnings, including Arrow querying, mapping, and real mirai workers. Focused
checks verified optional-package and empty-inventory guards, a tiny installed
NAD Arrow dataset, and session-state/temporary-file cleanup after injected
errors. Bulk installation was mocked; tiny real archives exercised the packer.

Revised archive: addr_2.1.0.tar.gz (7,073,794 bytes).
SHA-256: e2942a63a7961f667086c6ba82e26bcfdc12bcb0f1d7b9a6d32b3add006edd2d

The records below describe earlier revisions and checks.

Overall-checktime follow-up

The revised submission from commit 77c64a5 resolved the example and spelling
flags. Its Windows pretest still exceeded the overall checktime limit:
https://win-builder.r-project.org/incoming_pretest/addr_2.1.0_20261030_202203/
The examples took 33 seconds, but the tests took 456 seconds and the Rust
build took 112 seconds. All 844 Windows test expectations passed.

Two integration tests now use six representative inputs instead of 100.
The prepared-reference test retains the full packaged reference, several
ZIP groups, reordered/duplicate matches, and ZIP-only fallbacks. The real
mirai test still starts two workers, processes three ZIP groups, restores
input order and duplicates, and checks matched and missing results,
geographic coordinates, and S2 cells. No tests were disabled and package
behavior is unchanged.

The revised source archive passed R CMD check --as-cran on macOS arm64,
R 4.6.1, with 0 errors, 0 warnings, and only "New submission". All 865
test expectations passed with 3 opt-in live-download skips. Test elapsed
time was 17.8 seconds; PDF and HTML manuals passed. A separate same-machine
profile measured 16.9 seconds across test cases, down from 28.0 seconds.

The existing release workflow checks the identical source archive with
Linux R-devel, and the platform matrix checks Windows release and R-devel.
CI runner timing is not a guarantee of the CRAN check farm's runtime.

Pretest follow-up

The 2026-10-30 incoming pretest of the original archive reported two NOTEs
on Windows and one on Debian:
https://win-builder.r-project.org/incoming_pretest/addr_2.1.0_20261030_170256/

- The Windows examples for addr_match and addr_left_join took 52.99 and
  39.35 seconds. Both now use small, explicit reference tables instead of
  matching against the 5,000-row NAD fixture. All example code still runs;
  it demonstrates fuzzy matching, partial match stages, prepared reference
  reuse, and duplicate-row joins. Package matching behavior is unchanged.
- DESCRIPTION now uses "Locate" and "locates" instead of the flagged
  "Geocode" and "geocodes". The description still explains address-point
  matching and coordinate estimation from Census street address ranges.
- "New submission" is expected for this package's first CRAN submission.
  The original pretests had no errors or warnings; Debian examples passed.

Validation after these fixes on macOS arm64, R 4.6.1: a freshly built source
archive passed R CMD check --as-cran with 0 errors, 0 warnings, and 1 NOTE
("New submission"). Local and remote incoming checks were enabled. The
addr_match and addr_left_join examples took 0.441 and 0.176 seconds elapsed.
All 856 test expectations passed; only the 3 opt-in live-download tests were
skipped. PDF and HTML manuals passed. The PR platform matrix checks the
revised source on Windows, Linux, and macOS.

A fresh source archive is required for any resubmission. The archive and
platform results below describe the original submission, before these fixes.

Original submitted source

- addr_2.1.0.tar.gz, built with R 4.6.2 on Linux from commit 4a3587c.
- Size: 7,075,216 bytes.
- SHA-256: 15ba84e0225aad0044e3ba201631583d2b497706cf542703b62e1512b00c636a
- Source artifact and exact-tarball R-devel check:
  https://github.com/geomarker-io/addr/actions/runs/41069125159
- Updates to this file do not affect the archive; cran-comments.md is excluded
  from the source package.

Original-archive checks performed on 2026-10-30

- macOS arm64, R 4.6.1: R CMD check --as-cran completed with 0 errors,
  0 warnings, and 1 NOTE: "New submission". Both local and remote incoming
  checks were enabled, using the official stat.ethz.ch CRAN mirror for metadata.
  There is no development-version NOTE. Tests: 856 passes and 3 opt-in live
  TIGER download skips. PDF and HTML manuals passed, with checkbashisms and
  HTML Tidy 5.8.0 available.
- Ubuntu 24.04.5, R-devel (2026-10-26 r90766): the identical source archive
  passed R CMD check --as-cran, including PDF and HTML manuals, with 0 errors,
  0 warnings, and 1 NOTE: "New submission". Remote incoming checks were enabled.
  This job deliberately omits arrow, dplyr, leaflet, mirai, and sf to exercise
  required-dependency-only use; their absence is reported as INFO. Full suggested
  dependencies are exercised by the local and other platform checks.
- urlchecker: no invalid URLs found.
- Release platform matrix:
  https://github.com/geomarker-io/addr/actions/runs/41069125122
  Release R on macOS, Windows, and Linux; Windows/Linux R-devel; Linux R-oldrel;
  R 4.2.0 with Rust 1.71; and installed CLI validation all passed.
  Windows R-devel (2026-10-29 r90794 ucrt) reports Status: OK, with 844 test
  passes and 5 skips (3 opt-in downloads and 2 Unix-specific tests).

Minimum-version notes

The R 4.2.0 / Rust 1.71 job has 0 errors, 0 warnings, and 3 NOTEs, with 843 test
passes and 5 skips (3 opt-in downloads and 2 absent optional interfaces):

- The suggested packages listed above are deliberately absent.
- Installed size is 16.4 MB, dominated by an 11 MB Rust-linked library from
  the minimum supported compiler. Bundled data and documentation are each
  below 5 MB, and the source archive is below 10 MB.
- R 4.2 codetools treats property names passed to S7's compatibility `@`
  accessor as undefined globals. These are address properties, not free-variable
  lookups. The package follows S7's conditional import guidance for R < 4.3;
  current R and R-devel checks do not report this note.

Installation and external data

Rust sources and dependencies are bundled in src/rust/vendor.tar.xz. Builds use
cargo --locked --offline and at most two compilation jobs; neither Rust tools
nor dependency code are downloaded at installation. Cargo/rustc >= 1.71 are
required. DESCRIPTION credits upstream contributors, and COPYRIGHTS and
RUST-LICENSES preserve detailed notices. Post-link cleanup removes Rust build
intermediates while retaining Makevars and C objects for R's symbol checks.

Loading addr does not access the network. The national NAD download recipe
is in help text; county TIGER download examples use \donttest with optional
dependency guards. Live-download tests are opt-in and skipped on CRAN. Local
fixtures exercise geocoding and data management. The optional mirai integration test
skips narrowly recognized prohibited or unsupported localhost sockets.

On-demand NAD/TIGER data are stored beneath tools::R_user_dir("addr", "data").
stow manages source inventory and cleanup; addr's removal helpers manage
processed counties and their manifests, with previews by default. A missing-
county preflight and retained-data notice make automatic geocoding installs
visible. Packaged fixtures and references retain their source attribution and
reuse terms in DATA-SOURCES. The Eviction Lab hotspot database is separately
licensed under ODC-BY 1.0; LICENSE.note and ODC-BY-1.0 preserve its terms, also
embedded with attribution in the fixture. Addr's own software is MIT-licensed;
vendored Rust license terms are preserved separately.
