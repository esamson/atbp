# DMARC aggregate report viewer V1

Source spec: SPEC.md

Implement the local `atbp dmarc` command described in [SPEC.md](../SPEC.md). An administrator should be able to open one HTML file and trace its totals and authentication failures back to a receiver, reporting window and input. The [implementation checklist](todo.md) gives the acceptance criteria and verification for each slice.

## Implementation order

| Task | Observable result | Depends on |
| --- | --- | --- |
| 1 | A plain XML report produces a weighted HTML summary with all four alignment combinations. | — |
| 2 | The registered command safely refreshes the local file, prints its path and opens it. | 1 |
| 3 | The same command reads gzip and ZIP inputs and explains partial results. | 2 |
| 4 | Equivalent copies count once. Disputed reports appear separately with each source and its evidence. | 3 |
| 5 | The page shows receiver coverage, IP volume and policy evidence across domains and windows. | 4 |
| 6 | The page lists affected groups in priority order with their authentication details and provenance. | 4 |

Review a plain report through the CLI after task 2, review a mixed directory after task 4, and run the full CLI suite and desktop check after tasks 5 and 6. Tasks 5 and 6 use the same selected reports and can be verified independently. Implement them in order if they touch the same renderer.

## Fit with the repository

- Register `Dmarc.command` alongside `TraceViz.command` in `cli/src/main/scala/ph/samson/atbp/cli/Main.scala`. Follow `TraceViz.scala` for the command definition and `ToolCommand.run(conf)` for execution. Propagate failures to the existing exit handler in `Main`.
- Keep reading, analysis and rendering in the sibling `ph.samson.atbp.dmarc` package of the existing `cli` project. Carry the file/member identity alongside each parsed report. Use pure functions for alignment, copy comparison, aggregation and rendering. Scope directory, archive and output resources with ZIO, and inject the browser opener so command tests can observe publication order.
- Use the CLI module’s existing ZIO Test dependencies. Follow `PlateParallelismSpec.scala` for argument parsing and scoped temporary files. Author fixtures from the spec using fictional reports and generate compressed variants during tests. Keep private inputs and their derivatives out of every artifact, including commit messages. Keep generated HTML out of version control.

## Reviewed decisions

- **Conflicting copies.** Group by receiver, policy domain and report ID. Compare parsed content, including window, policy, rows and raw details, independent of encoding, XML formatting and row order. If any copies disagree, exclude the entire identity from all aggregates and affected-group tables. List it once as disputed, naming each file/member and showing the differing evidence and candidate counts. If every parsed report is disputed, publish and open the page with the disputes visible and the pass rate labelled “unavailable.”

- **ZIP processing limits.** If the archive-wide expanded-byte or entry-count limit prevents finishing a ZIP, stop reading that archive. Keep each fully read and parsed report eligible for the usual duplicate and conflict checks. Discard any unfinished member and continue with the next file. Mark the published summary partial, name the archive and limiting condition, and identify the stopping member when known.

  In task 3, choose explicit production limits for expanded bytes per input/member, cumulative expanded bytes per archive and ZIP entry count. Check limits while reading and test their boundaries with small injected values.

- **Publication.** Write and close a temporary file in the output directory, then atomically replace `dmarc-report.html`. If writing or replacement fails, preserve the previous report, remove the temporary file, explain the failure and exit nonzero before launching the browser. After successful replacement, print the absolute path and open its file URI. A browser failure leaves the published file available at that path.

## Follow-up plan for the seven required review changes

The V1 implementation above is complete. The follow-up applies the same [source spec](../SPEC.md) and uses the numbered regression cases in the [checklist](todo.md#required-review-changes). Each task starts with a synthetic case that exposes the reviewed behavior and ends at the observable CLI or HTML result.

| Phase | Task | Implementation boundary | Dependency |
| --- | --- | --- | --- |
| Command input | 7. Reject surplus arguments | Validate the complete DMARC positional argument list at dispatch. | Existing command |
| Command input | 8. Resolve the requested directory | Resolve the original path through the filesystem before listing or publishing. | Independent of 7, shares command tests |
| Report input | 9. Reject recordless reports | Return a parse failure through the existing per-source diagnostic path. | Existing XML reader |
| Report input | 10. Bound ZIP metadata | Bound directory metadata work before eager indexing or use bounded traversal. | Existing archive reader |
| Aggregation | 11. Unify policy-domain identity | Use a locale-independent comparison key for selection and coverage. Preserve reported spelling in source evidence. | Existing selection and coverage |
| Aggregation | 12. Unify source-IP identity | Compare locally parsed literal addresses in row equality and source volumes. Carry original evidence into dispute rendering. | Shares selection and coverage with 11. Land after 11. |
| Publication | 13. Return after browser handoff | Use a Linux desktop launch API that reports acceptance or failure independently of browser lifetime. | Existing publish, print and open sequence |

Tasks 7–8 share the registered command entry point. Tasks 9–10 converge on the skipped-input result. Tasks 11–12 share the keys used by duplicate selection, dispute evidence and coverage. Task 13 can be tested independently using a controlled launcher. Run integration checkpoints after each phase.

For task 10, distinguish a metadata-budget failure before any member opens from an entry or expansion limit reached after processing begins. Keep completed reports in the latter case. Account for metadata sizes before allocating an index and keep existing member isolation, checksum validation and expansion budgets. For task 13, verify the chosen API on a Linux desktop. Process creation alone cannot confirm that a desktop handler accepted the URI.

## Second review follow-up

Tasks 14–16 address the review of the seven fixes above. Each depends only on the existing implementation. Start with the archive reader because it enforces the memory limit on external input. Then verify dispatch before testing publication through the same executable. The full CLI and desktop checks depend on all three tasks. See the [acceptance checklist](todo.md#second-review-follow-up).

1. **14. Keep the ZIP metadata budget attached to the archive being read.** Replace the handoff from `DmarcZipMetadata.validate(path)` to `openZip(path)` in `DmarcInputs` with scoped access to one open archive. Enforce the budget before allocating an index and use the bounded metadata for member access. Another pathname attribute check would still leave a gap. Preserve central-directory member isolation, including the ability to continue after a corrupt member.
2. **15. Enforce directory arity during normal dispatch.** In `Dmarc.command`, consume the complete positional list and validate its length before constructing the command. Verify how the registered app reports that validation error and sets its exit status. Remove the root preparse from `Main`; command mapping can perform I/O, including the recursive directory walk in `Plate.Label`.
3. **16. Open the browser when GTK launch tools are absent.** Extend `DmarcPublication.openLinuxBrowser` with a desktop-aware handoff for systems without `gtk-launch`. Select a backend that can report launch acceptance independently of the viewer's lifetime. Validate that contract on a Linux desktop when choosing the fallback. Distinguish an unavailable helper from a rejected launch so each invocation makes at most one accepted handoff.
