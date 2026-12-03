# Source ownership and analysis lifetime

The session consumer owns source authority, analysis attempts, available results,
and publication. Disk readers and analyzers run privately and report products;
only the consumer can accept them. Source identity, source revision, and attempt
identity are separate: a revision is a source lifetime token, and retrying the
same revision creates a new attempt.

## Interfaces and responsibilities

`source-controller.rkt` exposes commands for request threads:

- `source-controller-observe-evt` acquires current source knowledge. For a file
  without an open buffer, each command is an ordered read barrier: it cannot
  reuse a disk read started before the consumer accepted that command. Concurrent
  observations share the next read. Open buffers require no disk read.
- `source-controller-analysis-evt` starts or joins analysis for a snapshot and
  replies with `Analysis-Handle`. Its `reusable-summary` field contains optional
  reusable immutable facts while the completion event is still pending. Its
  `completion-evt` is a newly scheduled attempt, or the installed result's
  completion when a current success is reused. A ready outcome takes precedence
  over reusable facts, including failure and stop.
- `source-controller-current-view-evt` asks the consumer whether a captured view
  is still current. It does not observe the filesystem.

Constructing a command event submits work immediately. Cancelling a request's
wait does not cancel shared work. Request callers must check cancellation before
submission and validate the target after waiting, including when using available
facts. A source revision certifies the server's accepted observation, not an
atomic filesystem transaction.

Cross-file definition and hover observe the target once per request. They use
that snapshot's analysis and perform a final owner view check without rereading
disk. An observed target change or invalidated acquisition ends target lookup;
definition returns RequestFailed and hover composes its local card. Neither query
reacquires or retries. A subsequent query observes
the target again. An external disk change that the server has not observed may
therefore leave an in-flight query answering from its original snapshot. Opening
a buffer during a pending disk read may complete acquisition with buffer text;
once acquired, that view must remain eligible through the query's final check.
Missing files, Check Syntax errors, and absent bindings supply no feature detail.
Read/worker failures end the request. Changing or closing the requesting document
ends it with ContentModified (-32801), including pending inlay-hint and
semantic-token requests. Hover has a 200-ms target budget; definition has a
10-second target budget. Both deadlines are captured at query construction and
include deferred dispatch, observation, queueing, and analysis. Budget expiry,
supervisor timeouts, or stopped target analysis permit hover's local card;
definition returns RequestFailed. Missing files, source syntax errors, and a
completed lookup without a binding remain successful no-detail results.
Unexpected worker/reader/composition failures remain errors, even at an expired
deadline. A ready broadcast failure takes priority over expiry. Hover fallback
checks requester freshness and shutdown before and after composing, without
checking its expired target budget again. Request waits never cancel shared work.

Binding lookup uses a complete lexically normalized native path, submodule list,
phase+space, and identifier. Dot segments collapse without filesystem access,
symlink resolution, or general case folding.
There is no query restriction on submodules or phase+space: matching Check Syntax
jump and definition-target callbacks suffice, including after upstream fixes.
Missing or inconsistent upstream binding information gives no detail; the query
does not fall back to a different submodule or phase. Target observation uses
`path->source`. Incoming file URIs establish the same identity at entry while
retaining their original URI for outputs, including disk snapshots. Analysis jump
paths complete relative to its load directory before normalization. Other relative
path callers use their current directory. Path-only outputs use standard `net/url`
encoding of the normalized complete path. Decoding and normalizing those outputs
recovers the source identity; original URI text need not match. Virtual identities
retain the full URI, including query and fragment.

The `owner` submodule exports operations for the session consumer only. Open
registers the buffer, restores matching retained analysis, and schedules fresh
analysis. Edit takes the registered buffer selected by the incoming URI, owns
the write lock, invalidates eligibility before the supplied
document mutation, and schedules the successor after releasing the lock. Its
mutation callback updates text and client version and must not acquire the same
buffer lock. Close handles retention, cancellation, and removal of publications.
`source-controller-refresh-analysis!` joins active work or starts another attempt
after completion; `source-controller-ensure-analysis!` also reuses a current
completed success. The command queue accepts named operations and worker
completions; it has no arbitrary callback command.

`source-controller.rkt` owns command submission, reply handling, and consumer
dispatch. `source-controller/source-owner.rkt` owns the private controller
record, construction, source transitions, acquisition policy, revision validation,
result routing, and shutdown ordering. The public interface calls semantic owner
operations and re-exports the supported interfaces; it cannot access record
fields or subsystem handles. The owner never imports the public interface.
Lifecycle and acceptance policy stay together in the owner so their revision,
locking, cancellation, and trace-transfer invariants remain local. Subsystems own
private records and collections; none imports or receives the controller:

- `workspace/source-store.rkt`: source authority, revisions, and change signals.
- `disk-reader.rkt`: `Disk-Reader`, ordered per-source disk reads and waiters. Only
  supervisor deadlines produce `Disk-Read-Timeout`, accepted as `Source-Read-Timeout`.
  Both are distinct from ordinary failure records, so classification is independent
  of match order. Reader-returned timeout records are wrapped as ordinary failures.
- `analysis-scheduler.rkt`: `Analysis-Scheduler`, shared queued/running attempts,
  FIFO dispatch, capacity, cancellation, and attempt completion.
- `supervised-worker.rkt`: `Supervised-Worker`, resource ownership, timeout and
  premature-exit detection. It suppresses worker stdout and releases resources
  before reporting a result. Cancelling work does not kill its supervisor;
  a resulting late message is rejected by the reader or scheduler.
- `analysis-publisher.rkt`: `Analysis-Publisher`, document analysis installation,
  workspace contributions, diagnostics, and Resyntax publication. Buffer
  operations require the controller-held SafeDoc write lock.
- `closed-analysis-cache.rkt`: `Closed-Analysis-Cache`, bounded completed analysis
  owned while files are closed.
- `completion-event.rkt`: `Completion-Event`, a single-owner first-value
  broadcast event, including when that value is `#f`.

Worker messages are opaque envelopes. Readers and schedulers check attempt
identity before invoking a synchronous acceptance procedure on the consumer:

- Disk acceptance receives the started view and read result, commits source
  knowledge, cancels analysis when that view changes, and returns the observer
  response plus the successor disk view. The reader then answers current waiters
  and starts any queued read using that successor view.
- Analysis acceptance receives the snapshot, kind, completion, parent completion
  (for Resyntax), and result. The controller validates revision and executor
  products, installs or discards analysis, and translates acceptance failures to
  terminal outcomes. The scheduler removes the attempt and resolves its event
  only after acceptance returns. Successful open-buffer analysis may enqueue
  Resyntax during acceptance; dispatch occurs after the command finishes.

These procedures run inline, do not wait for workers, and do not dispatch another
controller command. They are internal acceptance boundaries, not request commands
or a callback registry. Source replacement cancels affected work. The scheduler
also checks queued snapshot eligibility immediately before launch. Availability
lookup and reuse of completed success belong to the controller, not the scheduler.

The controller receives its publication workspace through `#:workspace`.
The default remains the process's `current-workspace`, also used by existing
workspace requests. Injecting a different publication workspace alone does not
create an isolated LSP session; the request layer must use that same workspace.
Its folders are also project roots for imported modules, as described below.

## Imports from open buffers

Each analysis attempt carries an `Analysis-Context`: an immutable table of the
open file buffers taken when the attempt is requested, the project roots, a
table the worker fills with every module file the expansion loads, and a
controller-owned kill-safe compile lock. An import of a file with an open buffer
reads that buffer, unsaved edits included. Two buffers for one path make that
import an error rather than a choice between them. When no other open buffer
differs from disk, modules below a workspace folder or the directory of an open
buffer compile and load through `compiled/racket-langserver` (leaving ordinary
`compiled/` untouched), using the shared compile lock and `.dep` traversal to
track transitive project dependencies. When any other open buffer differs from
disk, those project modules load from source via `source-snapshot` instead so
a compiled file cannot retain an older macro expansion. Libraries in installed
collections keep ordinary compiled loading, even below a project root.

The controller keeps, for each open buffer, the module files its accepted
analysis loaded. Opening, editing or closing a buffer starts a new attempt for
every other open buffer whose accepted analysis, or whose running attempt, has
loaded that file. The new attempt supersedes outstanding work for the same
revision and clears exact availability first, so queries wait for facts from
the new text. Acceptance compares the buffer texts an analysis read with the
current buffers; a product that read a buffer since changed, opened or closed
is not installed, and another attempt starts in its place.

## Available results and fresh completion

`SafeDoc-available` holds a completed product and the snapshot it analyzed.
`SafeDoc-analysis-completion` is the broadcast event for the attempt being
joined—either a newly scheduled one or a reused completed success's event.
Available analysis may answer queries while that event is pending. Restoring a
product never completes that event or starts Resyntax.

Only queued and running attempts occupy the scheduler's private attempt table. Every terminal
attempt is removed. An accepted available result retains its completion event,
so repeated acquisitions can reuse success without retaining the job. Resyntax
acceptance compares its parent completion with the installed result's completion;
same-revision retries cannot accept an old attempt's findings.

## Visual fallbacks, traces, and refresh recovery

Inlay-hint and semantic-token queries prefer available analysis under the current
source revision; otherwise they wait up to 30 seconds for fresh completion.
The request budget starts at query construction and survives replacement completion
events. Source `errors`, supervisor `timed-out`, a query deadline, or a stopped attempt
with the requester view still current permit reading the Doc's adjusted visual services
under its read lock. Arbitrary worker `failed` outcomes, reader failures, and encoding
failures remain errors. An accepted unsuccessful product clears exact availability
without replacing the adjusted trace; a successful product replaces it even if it has
fewer visuals. An empty fresh result is authoritative. Syntax failures still publish
diagnostics.

Each open Doc owns one adjusted visual trace. Incremental edits move surviving
token ranges and hint anchors in that trace; inlay-hint groups whose recorded source text
is changed or deleted are removed. Unrelated groups survive incremental edits;
full-document replacement resets the trace and clears all groups. Requests render
current positions directly from this state rather than replaying old JSON. Publication
replaces `Doc-trace` through `doc-update-trace!`; unsuccessful publication leaves that
same trace in place. There is no history of fallback responses or successive visual
traces retained for recovery. A queued `Visual-Delivery` holds only its response,
feature, requester view, and degraded marker until delivery.

Retained hints may temporarily show an earlier inferred type after an edit to
another expression or dependency. This approximation does not establish exact
analysis eligibility and cannot be restored as completed success.

Successful visual responses return `Visual-Delivery` envelopes through the session
consumer's command queue, on both immediate and deferred paths. The consumer checks the
requester view's permanent change event and shutdown before queueing the response.
An edit or close after rendering therefore cancels the delivery with `ContentModified` (-32801).
Successful open-buffer analysis acceptance asks the session to send each supported
`workspace/semanticTokens/refresh` and `workspace/inlayHint/refresh` request.
If exact analysis is already available when a degraded delivery reaches the consumer,
the consumer queues the response first, then refreshes that feature. Initialization's
corresponding `workspace.*.refreshSupport` capabilities gate these requests; shutdown
suppresses them.

Client replies use a loose JSON envelope: an envelope missing both `error` and `result`
produces an `InvalidRequest` (-32600) error response, while a present `error` takes precedence
over `result`. Refresh replies remove their registered handlers, and rejections are logged
without retry. Later successes may issue fresh refresh requests while earlier replies are
outstanding; clients without refresh support recover on their next feature request.

Fast local queries also keep their adjusted-trace fallbacks. Approximate traces
cannot be retained as completed successes. Non-success attempts may be retried.

## Other query boundaries

The visual fallback policy belongs only to full/range semantic tokens and inlay
hints. Other query paths keep these boundaries:

| Query | Availability and failure contract |
| :--- | :--- |
| Completion / signature help | Immediate local suggestions/signature, or valid empty/no result; no expansion wait. |
| Document highlights / symbols | Immediate local highlights/outline, or valid empty result; no new wait. |
| References | Existing immediate local/workspace search and scope; no claim of workspace completeness. |
| Rename / prepare rename | Existing binding lookup path; unavailable binding information supplies no rename. Visual fallback does not authorize edits from approximate binding facts. |
| Code actions | Immediate available actions; unavailable actions are omitted. Edit validity for the current document remains a requirement, not a new guarantee of this work. |
| Formatting / range / on-type formatting | Existing formatter execution, independent of analysis availability; formatter and dependency failures remain errors. |

Rename and code actions still read existing document services; this timeout work
adds no freshness certification to them. Broader binding/action freshness audits
and any required fixes are separate work, rather than reasons to extend visual
fallback to editing operations.

Refresh coalescing, tuning the 30-second visual wait, workspace reference
completeness, and invalidating hints affected by edits outside their recorded
source groups remain deferred.

## Close, restore, and retention

Closing an eligible file detaches its trace from the old Doc, moves its completed
product into closed retention, and clears the SafeDoc projections. Close also
cancels pending jobs, signals the old revision, removes the active workspace
contribution, and publishes empty diagnostics. Edits clear eligibility before
adjusting the trace, so an unfinished edit cannot enter retained storage.

Opening creates a new source revision. Exact text equality permits transferring
a retained trace into the new buffer, installing its contribution, and publishing
its Check Syntax diagnostics to the incoming URI. The restored available result
has no fresh completion in that lifetime. Every open schedules fresh analysis;
old completion events and Resyntax findings are never restored.

Closed-target definition and hover requests observe saved text before acquisition.
They may use matching retained facts while fresh analysis runs, then perform final
view validation. Text equality does not establish dependency freshness:
retained dependency information can remain stale until fresh analysis replaces it.
Neither current revisions nor fresh completion track external dependency changes.

Only closed files occupy retention: at most 64 entries by default, configurable
with `#:closed-analysis-limit`. Results are keyed by source ID in a private hash. Insertion
and successful text-matching lookups mark an entry most recently used; misses and
text mismatches leave recency unchanged. Insertion beyond capacity evicts the
least recently used result without changing source authority or live documents.
Reopening removes the entry before checking its text and transferring its trace,
so retained storage cannot keep a trace that a live document starts modifying.
A zero limit disables retention; evicted sources must analyze again. Existing
waiters retain their outcomes.
Virtual sources never enter retention. Shutdown stops work and clears retention.

`tests/lsp/source-controller-test.rkt` covers ordered observation through the
production consumer. `analysis-controller-test.rkt` covers attempt identity,
bounds, acceptance, available facts, cancellation, and URI preservation.
`closed-analysis-test.rkt` covers restoration, dependency changes, and eviction.
`closed-analysis-cache-test.rkt`, `disk-reader-test.rkt`,
`analysis-scheduler-test.rkt`, and `supervised-worker-test.rkt` exercise subsystem
interfaces, ownership, and completion ordering without exposing mutable records.

Integration tests use the production consumer and its named commands or LSP
messages. Tests that must order individual transitions or replay delayed worker
messages own an isolated controller on the test thread and call the same owner
operations directly. Assertions run on the test thread; command failures are
values only where the test explicitly exercises that production contract.

Visual fallback, requester cancellation, timeout provenance, and refresh ordering
are covered by `visual-query-test.rkt`, `target-timeout-test.rkt`, and
`refresh-recovery-test.rkt` in `tests/lsp/`. The controller visual scenario and
`tests/textDocument/inlay-hint-edit.rkt` cover surviving shifted hints, disturbed
groups, failed expansion, and authoritative repair.
