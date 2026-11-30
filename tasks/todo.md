# DMARC V1 implementation checklist

The criteria below come from [SPEC.md](../SPEC.md). Task numbers refer to the [implementation plan](plan.md). Each verification command names a proposed ZIO Test suite under `cli/src/test/scala/ph/samson/atbp/`.

## Phase 1 — Open one local report

- [x] **1. Read a plain XML report into a weighted summary.** No dependencies. Work in the `dmarc` reader, analysis, renderer and `DmarcSummarySpec`.
  - Parse receiver, policy domain, report ID, UTC window and counted rows. Reject DTDs, disable external entity resolution, bound input size and close resources even on parse failure.
  - Derive DMARC from aligned SPF or DKIM in `policy_evaluated`. With the spec’s four `example.test` rows, the rendered summary shows counts of 5 both, 4 SPF only, 2 DKIM only and 1 neither, giving 12 observations, 11 passes (91.7%) and one failure. Include a case where raw authentication and alignment disagree.
  - Verify with `sbt --client "cli/testOnly *DmarcSummarySpec"`. Assert the labelled summary values, include escaped report-controlled text, and verify that a synthetic document with a DTD is rejected before resolution.

- [x] **2. Publish and open the summary through the CLI.** Depends on 1. Work in `cli/Main.scala`, `cli/Dmarc.scala`, the local publication code and `DmarcCommandSpec`.
  - Register the optional directory argument. Exercise the current-directory default, relative and absolute paths with spaces, and help describing the formats, output filename and browser launch. Scan immediate regular inputs, ignoring subdirectories, unrelated files and existing output.
  - Create or refresh UTF-8 `dmarc-report.html` only after successful analysis and writing. The test opener must observe the already-printed absolute path and read the completed file at the supplied file URI. An opener failure produces a diagnostic and nonzero exit while leaving the new file readable.
  - Verify with `sbt --client "cli/testOnly *DmarcCommandSpec"`. Cover successful replacement, invalid/unreadable directories, zero usable reports and write failure. Seed prior output where possible and check its bytes and zero opener calls on pre-publication failures. Use controlled I/O failures where filesystem permissions are unreliable.
  - Force atomic replacement to fail after the temporary HTML is complete and closed. Check that the previous report is byte-for-byte intact, the temporary file was removed, a diagnostic was emitted, the command exits nonzero and the browser opener received zero calls.

- [x] **Checkpoint 1.** Run `sbt --client "cli/testOnly *Dmarc*Spec"`. Review the four-row report through the registered command, including a second run into the same directory.

## Phase 2 — Account for every input

- [x] **3. Read compressed inputs and report partial results.** Depends on 2. Work in the directory/archive reader, summary diagnostics and `DmarcInputSpec`.
  - Use the same XML reader for plain files, `.xml.gz` and each XML member of a ZIP. Read in place, keep source names and scope all streams. Enforce the expansion and entry limits in the plan while streaming.
  - A mixture of usable and malformed inputs still publishes and opens a page marked partial. Identify each skipped report or member and its reason. Retain readable ZIP siblings where processing can continue. If nothing is usable, preserve the previous page and return a diagnostic.
  - Verify with `sbt --client "cli/testOnly *DmarcInputSpec"`. Generate gzip and multi-member ZIPs from synthetic XML. Test equivalent totals per encoding, a bad member between good members, a non-XML member, a corrupt archive and inputs at and over the configured limits. Check that no members appear on disk.
  - Force the archive byte limit midway through a member and, separately, the entry limit between members. Include another valid file after the ZIP. Assert that completed reports remain eligible, the unfinished and unread members contribute zero observations, and the later file is processed. Check the partial notice for the archive, the limit reached and the stopping member when known.

- [x] **4. Count undisputed reports and show conflicts separately.** Depends on 3. Work in copy comparison, summary diagnostics and `DmarcDuplicateSpec`.
  - Group by receiver, policy domain and report ID before summing. Equivalent copies across files or members count once and are listed by source. The same ID under another receiver or domain counts independently.
  - When copies disagree, exclude the entire identity from the report count, observation totals, pass-rate numerator and denominator, and all downstream breakdowns. Show the disputed identity once with each source, candidate count and discrepancy. If every parsed identity is disputed, still publish and open the page with the pass rate labelled “unavailable.”
  - Verify with `sbt --client "cli/testOnly *DmarcDuplicateSpec"`. Add a pair claiming 12 and 15 observations to an undisputed baseline. Assert the baseline totals and rate, one dispute and both candidate counts in either input order. Also test conflicts over policy with equal counts, equivalent re-encoded/reordered copies, independent identities and a directory containing only disputed copies.

- [x] **Checkpoint 2.** Run `sbt --client "cli/testOnly *Dmarc*Spec"`. Review one synthetic mixed-directory result and reconcile the displayed report and observation counts with the selected sources, skipped-input reasons and conflict notices.

## Phase 3 — Explain the observations

- [x] **5. Show coverage, source volumes and policy history.** Depends on 4. Work in aggregation, the HTML renderer and `DmarcCoverageSpec`.
  - Display reporting dates in UTC, receiver coverage and totals, distinct reports, weighted observations, pass rate and source IP volumes. Keep policy domains distinguishable and use deterministic tie ordering.
  - Show published policy by domain, receiver and reporting window alongside observed disposition counts. Preserve evidence of policy changes across windows and disagreements between receivers.
  - Verify with `sbt --client "cli/testOnly *DmarcCoverageSpec"`. Assert 9 observations for `192.0.2.10` and 3 for `192.0.2.20` in the four-row report. Add a second fictional receiver with independently calculated totals, another domain, changed policies and tied counts. Assert attribution in the labelled HTML tables.

- [x] **6. Trace affected observations to their source.** Depends on 4. Work in affected-group aggregation, the HTML renderer and `DmarcEvidenceSpec`.
  - List full failures first, then SPF-only passes, then DKIM-only passes. Exclude both-pass rows from this listing. Keep UTC window, domain, receiver, source IP, weighted count, both alignment results and filename/member visible for each group.
  - Show available raw authentication details, including signing domains and selectors, and label absent details “unreported.” Describe observed evidence without claims about ownership, intent or delivery. Produce self-contained UTF-8 HTML with labelled tables and escaped report text, source names and diagnostics.
  - Verify with `sbt --client "cli/testOnly *DmarcEvidenceSpec"`. Assert group order and counts of 1, 4 and 2 in the four-row case, separation across sources/windows, missing details, and literal display of synthetic XML/HTML special characters.

- [x] **Final checkpoint.** Run `sbt --client "cli/test"` with only synthetic fixtures available. On a desktop, use the newly built CLI to run `atbp dmarc reports/` against synthetic reports and confirm the default browser opens the file at the printed path. Review its summary and trace one failure to its input.
- [x] **Before each Scala commit**, stage all intended files including new sources, run `sbt --client fixup && git status`, stage any intended changes and repeat until fixup succeeds and the same status check shows no outstanding work for the commit. Include its formatting in that commit. Follow [AGENTS.md](../AGENTS.md) for build-definition edits.

## Required review changes

### Command input

- [x] **7. Reject extra positional arguments.** In Dmarc and DmarcCommandSpec, exercise the registered CLI with two directory arguments, a valid report in the first directory and seeded HTML. Require a usage diagnostic, nonzero exit, identical old bytes and zero opens. Cover the default and a single path with spaces. Run `sbt --client "cli/testOnly *DmarcCommandSpec"`.
- [x] **8. Resolve directories using filesystem semantics.** In Dmarc.runWith, resolve the supplied directory before scanning. Test a missing component followed by `..` against a parent containing usable input and old HTML. Require failure, preserved bytes and zero opens. Also test a directory symlink followed by `..` where lexical and filesystem parents differ. Verify that only the filesystem parent receives the report and printed URI resolves to it. Run `sbt --client "cli/testOnly *DmarcCommandSpec"`.
- [x] **Command checkpoint.** Exercise both invalid invocations through the executable with a controlled opener. Check exit status, diagnostics, prior output and opener calls.

### Report input

- [x] **9. Reject metadata-only feedback.** In DmarcXml require at least one record. In DmarcInputSpec and DmarcCommandSpec, a recordless XML alone must preserve old HTML and fail before launch. Beside usable input it must produce partial results, name the source and missing record, and contribute zero reports. Run `sbt --client "cli/testOnly *DmarcInputSpec *DmarcCommandSpec"`.
- [x] **10. Bound ZIP metadata before indexing.** Update DmarcInputs and DmarcInputSpec. Use a small injected limit and synthetic archives at and above it. Verify bounded metadata reads or rejection before eager index construction, the limiting diagnostic, and successful processing of a later file. Retain the completed-member, corrupt-member, ignored-entry and expanded-byte boundary cases. Run `sbt --client "cli/testOnly *DmarcInputSpec"`.
- [x] **Input checkpoint.** Run `sbt --client "cli/testOnly *Dmarc*Spec"`. Inspect a mixed-directory result for selected counts, skipped sources and reasons.

### Aggregation

- [x] **11. Count a policy domain consistently across case variants.** Update DmarcSelection and DmarcCoverage. Two equivalent three-observation copies for example.test and EXAMPLE.TEST must show one report, three observations and both filenames. Changing a count must create one dispute. Distinct IDs from the same receiver across those spellings must share one coverage group and combine their IP volumes. Run `sbt --client "cli/testOnly *DmarcDuplicateSpec *DmarcCoverageSpec"`.
- [x] **12. Count IPv6 spelling variants as one address.** Update row comparison, dispute evidence and coverage together. In distinct reports, compressed and expanded spellings of the same IPv6 address with three observations each must produce one six-observation volume row. In equivalent copies they must yield one three-observation report. A different count or address must still produce a dispute with both candidates’ evidence. Use literal parsing with no DNS lookup. Run `sbt --client "cli/testOnly *DmarcDuplicateSpec *DmarcCoverageSpec *DmarcEvidenceSpec"`.
- [x] **Aggregation checkpoint.** Run the DMARC suites and reconcile a synthetic directory containing case variants, IPv6 variants and one disputed identity across summary, coverage and evidence tables.

### Publication

- [x] **13. Finish after Linux browser handoff.** Update DmarcPublication and command/publication tests. With a controlled launcher that acknowledges the URI and keeps the viewer alive, assert the CLI finishes while the viewer is still open. Verify that immediate launch rejection returns nonzero and leaves the completed file at the already printed path. Run `sbt --client "cli/testOnly *Dmarc*Spec"`.
- [x] **Final checkpoint.** Run `sbt --client "cli/test"`. On a Linux desktop, run the built CLI with synthetic reports and confirm the printed file opens in the default browser and the shell prompt returns while the report remains visible. Follow the repository staging and fixup loop for every Scala commit.

## Second review follow-up

- [x] **14. Read ZIP metadata and members from one bounded archive.** In `DmarcInputSpec`, use synthetic archives and a deterministic hook to replace the input pathname after opening it. Verify that only the opened archive contributes reports, or that the reader skips the changed input with a diagnostic. A later valid file must still count. Exercise metadata exactly at and just above the cap for classic ZIP and ZIP64. Verify rejection before indexing oversized metadata, resource cleanup, and existing CRC, entry-count and expansion-limit behavior. Run `sbt --client "cli/testOnly *DmarcInputSpec"`.
- [x] **15. Parse the registered command once.** In `DmarcCommandSpec`, drive the normal app entry point with `--quiet dmarc <dir> <extra>`. Require a usage diagnostic, nonzero exit, identical prior HTML and zero browser calls. Cover help, the default directory and one path with spaces. Verify a non-DMARC command's mapping runs once using a counting test command or an observed `plate label` directory expansion, without contacting Jira. Run `sbt --client "cli/testOnly *DmarcCommandSpec *PlateParallelismSpec"`.
- [x] **Input and dispatch checkpoint.** Run `sbt --client "cli/testOnly *Dmarc*Spec"`. Through the built CLI, check that an extra argument preserves seeded HTML and a valid mixed directory reports the usable inputs and the reason for each skip.
- [x] **16. Complete Linux browser handoff without gtk-launch.** In `DmarcCommandSpec`, simulate a missing GTK helper and have the fallback acknowledge the exact published file URI while its viewer stays alive. Require a single accepted handoff and a successful, bounded return after the path is printed. Exercise immediate rejection and absence of all supported launchers. Both must return nonzero and preserve the printed file. Retain the GTK success case. Run `sbt --client "cli/testOnly *DmarcCommandSpec"`.
- [ ] **Final checkpoint.** Run `sbt --client "cli/test"`. On a Linux desktop with `gtk-launch` unavailable to the CLI, run the built `atbp dmarc` against synthetic reports. Confirm the default browser displays the printed file and the command returns while the viewer is open. Follow the repository staging and fixup loop for each Scala commit.
