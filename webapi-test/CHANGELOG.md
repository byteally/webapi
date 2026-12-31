# Revision history for webapi-test

## 0.12.0.0 -- 2026-12-31 (zenbridge #2919: a host is told, before a move, what the case ran outside one)

**Breaking** only for a host written with the `MoveHost` constructor: it
has one more field. A host built from `defMoveHost` compiles as it did and
behaves as it did. Nothing about how a case is drawn, kept or replayed
changes, and a trace reads as before.

A move ends with a settle step, where its host waits for what the move
caused. A step outside a move has no such step. So a case's setup (a
seed, a reset) could still have work on its way when the case's first
move began, and whether that work met the move depended on how fast it
went.

* **The host is told before every move's begin step** (`MoveHost`'s new
  field `beforeMove`). It is handed a `MoveAhead`: the move that is next
  (its name, where it was written), and every call, effect step and fresh
  value the case ran outside a move since its last move settled, or since
  the case began. They are in the order they ran, as the same `MoveStep`
  a move's own steps are handed as. The list is empty when the move
  follows the one before it directly.
  * A host that has something to wait for waits there. The engine does
    not look at what the host does: a host that cannot go on stops its
    run by its own means, as it does in `caseBegins`.
  * It is called in every play of a case: a generated case, a narrowing
    try, a regression case replayed, a case played one step at a time.
  * What the host does there is not the move's: the move's allocation
    budget starts after it. Its time is the begin step's.
* `defMoveHost` does nothing there.

## 0.11.0.0 -- 2026-12-30 (zenbridge #2757: a judge says what it needs read)

**Breaking** for a host and for whoever builds a `Judge`
(`Test.WebApi.Prediction`). Nothing about how a case is drawn, kept or
replayed changes.

Before, a move's observing step was handed the move and nothing else, so a
host observed everything it could and each check picked its own part out
of that. A check about one order then walked every row the host had read,
for every order, after every move.

* **A judge says what it needs read** (`Judge`'s new field `asks`). It is
  called once for every move, after the move has run, with the move as it
  is about to be judged (`Judged`): its name, the case's things as they
  stand, and those the move made or picked. Its answer is of a type the
  layer above the engine chooses; the engine carries it and does not open
  it.
* **The observing step is handed it** (`MoveHost.observe` takes a
  `SomeAsk` after the move). The host reads for the case's own things and
  answers with the observation the judge's checks read, as before.
  * `noJudge` asks `()`. `defMoveHost` observes `()` whatever it is asked.
* **A judge that cannot say what it needs leaves its move inconclusive.**
  `asks` answering `Left`, or throwing, is a reason and not a failure: the
  host is not asked, no check runs, and the move reads "nothing could be
  observed: what the checks read could not be asked: …", as a move does
  when the host cannot observe.
* **A check's record says what it was judged from** (`CheckRecord`'s new
  field `restsOn`, written as `reads` in a trace's JSON). The judge names
  what each track's stage rests on (`stageReads`) and what each check
  rests on (`checkReads`), in the layer above's own words. A stage check
  carries its track's; a check about a thing its track's and its own, each
  once; a check across things its own. A step's own checks carry none.

To port a host: `observe = \mv -> …` becomes `observe = \mv ask -> …`. To
port a judge: add `asks`, `stageReads` and `checkReads`
(`asks = \_ _ -> Right ()` and two empty maps keep it as it was).

## 0.10.0.0 -- 2026-12-10 (zenbridge #2920: a play decided a move at a time)

On 0.9.0.0's step loop. Nothing a run that plays its cases whole does
changes; a kept case reads and replays as before.

* **A play on the step loop may be decided before each move**
  (`Test.WebApi.Stepwise`): `propDLChosen` and `replayCasesChosen` take a
  `Stepper`, asked at every pause with a `Pause` and answering a
  `Decision`. `propDLStepped` and `replayCasesStepped` are those two with
  a stepper that only waits (`waiting`), their behaviour as it was.
  * A `Pause` carries the case's own next move while the play follows a
    case (`ahead`), the moves the program allows from here (`ways`: each
    with the weight its branch carries and every way it may begin, one for
    each thing a move's pick may take), whether the case may end
    (`mayEnd`), whether the play still follows a case (`following`), the
    model and the values bound so far, the case as played so far, and
    `plan`.
  * `plan` works a move out and plays none of it: the program is walked
    through the move on the model alone, each value drawn. A `Choice`
    names the move (none: one drawn by the program's weights), which way
    it begins (none: one drawn), the values held for its draws and an
    attempt number. The same seed, pause and attempt give the same move.
  * A `Planned` move shows its values by their place among the move's
    draws and the rule that drew each, the fresh values it will make (by
    label, not made), the move as a case keeps it, and the model once it
    has settled as predicted.
  * A value held (`Hold`) must be one its draw could have produced when
    `must` is set, and the move is refused naming the draw; otherwise a
    value that does not fit is drawn again and the move says so.
  * A `Decision`: the case's own next move plays (a known case with none
    left ends); another move plays, and the play follows no case from
    there; or the case ends (what the program writes after its moves still
    plays).
  * The stepper's `playing` is told the case with the move about to play
    in it (the move's number, the case's size, its items), before any of
    the move is performed.
* **A pick may say where it was written** (`Test.WebApi.Case.Written`,
  `Test.WebApi.Moves.forAllWritten`): the trail of the rule that draws it,
  what it is drawn from (the words of the layer that wrote the draw), and
  whether a value is one the draw could have produced. A case keeps it as
  the plain pick it stands for, under the same type word, with its place
  beside it (`"at"`, absent from a case kept before). The generator and
  the narrowing are `forAllNonVariableQ`'s: the same value under the same
  seed.
* `Test.WebApi.Moves.pickAt` draws its thing by such a pick:
  `["thing", track, stage]`, drawn from the things it chose among, by id.
* **A case played on the step loop is kept as played**
  (`Test.WebApi.Trace.caseAsPlayed`). A drawn case that fails on the loop
  is in the trace as far as the move it failed in, not with the moves the
  property drew after it; replayed, it fails at the same step.
* The `moves` suite gains a group of 30 checks (148 in all): a case nobody
  drew, chosen a move at a time and kept; the same on a platform that does
  not acknowledge a replacement; a person's values (held, refused, drawn
  again), the fresh value named, the prediction fed; a draw by the
  scenario's weights; a known case left part-way, and one played past its
  last move; a property's run closing the case in its record as played.

## 0.9.0.0 -- 2026-12-10 (zenbridge #2920: a case played on the step loop)

A case can be played one step at a time, and the play that waits before a
move is built on that. Breaking: the recorder's call before a move
(0.8.0.0) is removed, and quickcheck-dynamic is needed at 4.0.1.2 (the
byteally fork with `runSteps` exported). A run that waited before no move
plays as it did.

* **`Test.WebApi.Stepwise`, new: the step loop.**
  * The replay walk as a value: `Walk`, `walkStart`, `advanceItem`,
    `walkTest`. `replayStepwise` is `Replay.replayTest` by `advanceItem`
    alone, the items handed over one at a time. Where two ways on take the
    same item both stay open (quickcheck-dynamic's `stepDLWitness` and
    `stepDLStep`), so nothing is gone back on.
  * A step is played as soon as the walk reaches it, on the state and the
    environment the steps before it left (`runSteps` called with one
    step).
  * `replayCasesStepped` is `replayCasesDL` on the loop, and
    `propDLStepped` is `propDLTraced` on it. Each takes a call made before
    every move (`MoveNext -> IO ()`), with what the removed call
    promised: on the case's thread, free to block, every earlier step
    final and handed to the sink, nothing of the move begun, what it
    allocates charged to no budget, a blocked call cut as a settle is.
  * Both record as the plays they stand in for: the same steps, closes and
    phases, and what `runActions` tabulates. `propDLStepped` draws with
    `propDLTraced`'s generator, so the same case under the same seed and
    size.
* **A stepped play narrows nothing.** `propDLStepped` has no shrinker: a
  case that fails is the run's finding as it was played, and the trace's
  `narrowed` is that case. Before, a failing case played with the call
  before a move started its narrowing tries, each one played up to its
  first move.
* **Removed (breaking):** `Trace.withBeforeMove`, `Trace.moveAhead` and
  `Trace.MoveAhead` and the recorder's field behind them. The loop's call
  is given a `Stepwise.MoveNext`, with the fields `MoveAhead` had. The
  state model's `perform` no longer waits at a move's begin step.
* `Trace.phaseNow` is exported: the play a recorder is in.
* The `moves` suite: the section for the call before a move is replaced by
  three, 34 checks. The walk an item at a time against the whole walk
  (600 tests drawn anew each run, every prefix of each, a case whose move
  is gone); a regression case played both ways (ends, step records, the
  calls and what the platform held at each, over 60 drawn cases on a
  sound and on a buggy platform, and a case the program no longer plays);
  and a property's drawn cases on the loop (the run a call that returns
  at once gives is the whole run's, event for event; the failing case is
  the whole run's, not narrowed; the calls, the cut, the budget).
  `heavyWork` is no longer inlined: floated out at a constant call, its
  second measure read nothing allocated.

## 0.8.0.0 -- 2026-12-02 (zenbridge #2721: a call before each move; #2918: a track names its things)

Three additions for a case played one move at a time, none of which names
a host's own ideas. A run that uses none of them plays as it did. Two are
breaking for a consumer that writes the constructors: `CheckRecord` and
`Judge` each gain fields.

* **A recorder may wait before each of a scenario's moves**
  (`withBeforeMove :: (MoveAhead -> IO ()) -> Recorder -> Recorder`): the
  move plays when the call returns.
  * It is called for every move of every play, a regression case replayed,
    a generated case and a narrowing try alike. `MoveAhead` carries the
    play (`phase`), the move's `name` and where it was written (`info`).
  * It is called on the thread that plays the case, before the move's
    begin step is performed and with asynchronous exceptions as the case
    has them, so it may block for as long as it likes. Every step before
    the move is final by then: a recorder with a sink has handed it over,
    and nothing of the move has been.
  * It answers nothing. A caller that wants the play to stop there cuts
    the run: a blocked call is interrupted as a move's settle is, and
    `closeCut` closes the case at the last step of the move before.
  * What it allocates is charged to no budget (`Budget.unbudgeted`, new:
    the limit lifted while an action runs, the counter put back after).
    A person's wait is not the case's work.
  * The state model's `perform` makes the call (`moveAhead`), as a move's
    begin step starts. A recorder without one costs a `Maybe` per move.
* **A check's record says what a comparison compared.** `CheckRecord`
  gains `expected` and `observed` (breaking: new fields; `"expected"` and
  `"observed"` in its JSON, null when absent). A stage check fills them
  with the stage the thing was predicted at and the stage it was observed
  at, whether or not they agree: until now both were only in `why`'s
  text, and only when they differed. Neither is given when the stage
  could not be read, nor on a check that compares nothing.
* **A track names its things** (zenbridge #2918). `Judge` gains `nameOf`
  (breaking: a new field), a `NameOf` by track: a name a person knows the
  thing by, read off the thing once its values are known. `CheckRecord`
  gains `name` (`"name"` in its JSON): every check about a thing carries
  it beside `subject`, which stays the engine's own name (`orders #1`),
  the same through a case. A track with no `NameOf`, or a name that
  cannot be worked out, leaves it out.
* `plainCheck name result` builds the record of a check about no thing
  that compares nothing, so a field added later breaks no caller.
* The `moves` suite gains two sections, 17 checks: the call before a move
  (once per move in each kind of play, the sink's state at each call, a
  call that never returns cut from outside, the budget) and the record's
  new fields.

## 0.7.1.0 -- 2026-12-03 (zenbridge #2923: narrowing keeps the failure it started from; a step says what it allocated)

Two additions to a run's trace. A `StepRecord` and a `RunTrace` gain a field
each, so code that builds either with its constructor names the new field
(`allocated = Nothing`, `otherFailure = Nothing`); code that reads them is
untouched.

* **A narrowing try counts as failing only when it fails a check the first
  failure failed.** QuickCheck takes any smaller case that fails, whichever
  check failed. A try that failed another check then replaced the first
  failure, and the narrowed case, and the regression case kept from it,
  were for another fault than the one the run found.
  * What a case failed is the checks that did not hold on its failing
    steps, by name; a step that failed on its own call, with no check, is
    known by its operation (`checksFailed`). The move is not part of it: a
    check tied to a stage is judged after every move while its thing rests
    there, so the move it fails after is whichever came next.
  * A try that fails differently answers QuickCheck as not failing (a
    discard, as a move that did not settle answers), so narrowing goes on
    from the last try that failed as the first failure did. Its line reads
    `failed`, `taken: false`.
  * **The first such try is kept in full**, with its case, as
    `RunTrace.otherFailure` (`other_failure` in the JSON): a second finding
    of the run. It is not narrowed.
  * The limit: two faults that fail the same check still read as one.
  * Without a recorder the steps' checks are not kept, and narrowing is
    QuickCheck's own, as before.
* **A step's record says what the step allocated** (`StepRecord.allocated`,
  `allocated` in the JSON): the bytes the case's thread allocated from the
  step before it becoming final to this one becoming final, by GHC's
  allocation counter, the figure a case's and a move's budget are spent in
  (`Test.WebApi.Budget`, which exports `allocatedSoFar`). A case cut on its
  allocation budget now shows where the budget went. None on a step its
  case's cut left open.

## 0.7.0.0 -- 2026-11-19 (zenbridge #2715: what a move's host is told, and what it may say)

Four things a scenario's host could not do, none of which names a host's
own ideas. All are breaking for a host that builds its `MoveHost` with the
constructor: build it from `defMoveHost` (`defMoveHost {settle = …,
observe = …}`), and a field added later breaks nothing.

* **The host is handed a move as it was played** (`MovePlayed`: its name,
  where it was written, its own steps in order). `settle` and `observe`
  take it as their first argument (breaking), and so does `verdict`.
  * A step is a `MoveStep`: its kind, where it was written, its operation,
    a call's request as it went out (`Sent`) and what the step gave
    (`Answered`). These are the values the engine held, not the trace's
    text: nothing is rendered, clipped or masked. A host reads them by a
    cast to its own types, `sentAs @POST @SomeRoute step` and
    `answeredAs @SomeAnswer step`.
  * The steps are the move's calls, its effect steps (a foreign transform,
    a host's own step: no request, the result as its value) and its fresh
    values. Its begin and settle steps, a context switch, a step that only
    moves the model and a model's extended action are not among them, nor
    is any step outside the move.
  * No recorder is needed. A step that fails ends its case before the
    move's settle step, so every step handed over has its value.
* **The host has its word on a move once the checks have run**
  (`verdict :: MovePlayed -> SomeObservation -> [CheckRecord] ->
  WebApiSessions apps MoveVerdict`): it sees the move, what was observed
  and every check's record, and answers a reason the move is inconclusive
  and the evidence it noted.
  * **The engine keeps the order.** A check that failed fails the case, and
    the host's reason stays with the failure. When every check held and
    the host gave a reason, the move is inconclusive: its case is
    discarded, as one that did not settle is.
  * The settle step of such a move keeps what its checks left (each check,
    the labels, the model and the stage after it) and is marked
    `inconclusive`. A move inconclusive before its checks (`settle` or
    `observe` answered `Left`) has no check of its own, as before.
  * A regression case that ends this way on replay reads `inconclusive`,
    with the reason: never `passed`.
* **The host attaches evidence to a move** (`Evidence`: a `kind` of the
  host's own, one line `what`, an optional JSON `detail` carried as it
  is). Evidence changes no outcome.
  * It is kept on the move's settle step (`StepRecord.evidence`, breaking:
    a new field; `"evidence"` in its JSON), so it goes wherever the step
    goes: a sink, the first failure, the narrowed case, a replay, a cut
    case.
  * A failing move's evidence is listed in the failure's text, under its
    failed checks (`evidence, <kind>: <what>`). A reason the host gave
    when a check failed is kept as one more item, of the engine's own kind
    `otherwise inconclusive`.
  * The run's trace counts it by kind over the generated cases that
    counted (`RunTrace.evidence`, breaking: a new field): how many cases
    and moves carried it, and the first three in full. An inconclusive or
    discarded case counts nothing, as for the labels and the moves.
  * The record bounds it (`boundEvidence`, `evidenceLimit`): a line is
    clipped at 4,000 characters, a detail over 32,768 bytes as JSON is
    replaced by `{"dropped": bytes}`, and a move keeps 100 items, the rest
    counted in one last item of the kind `evidence not kept`.
* **The host is told that a case begins** (`caseBegins`): once before the
  first step of every play, a generated case, a narrowing try and a
  regression case replayed alike.
* `newWebApiSessionsCxt` replaces `initWebApiSessionsCxt` and `tracingCxt`
  (breaking): a case's context holds the move it is in, so one is made for
  each play.
* A run that uses none of this costs what it did. The 0.6.0.0 `moves`
  suite, its host ported by two lines, allocates +0.09% at -O0 and -0.11%
  at -O2 against 0.6.0.0.

## 0.6.0.0 -- 2026-11-18 (zenbridge #2741: a recorder's sink)

* **A recorder hands what it records to a sink, as it happens**
  (`newRecorderTo`, `TraceEvent`), so a run can be followed while it plays.
  * `StepEnded phase step`: each step once, when it is final. That is as
    soon as its checks have run (`sealStep`, which the state model calls
    after a step's postcondition, or after its inconclusive mark), not when
    the next step is pushed: a move's own step is handed over before its
    settle step begins. A step whose checks never ran (it failed, or its
    case was cut) is handed over as its case closes.
  * `CaseEnded phase close`: a play closed, after its last step
    (`CaseClose`: its outcome, the step it failed at or reached, why, its
    moves, the labels that held). A case QuickCheck discards closes too.
  * `Phase` tells a replayed regression case, a generated case and a
    narrowing try apart (`{"replay": 1}`, `{"case": 2}`, `{"try": 3}`).
  * The sink is called on the thread that plays the case, with asynchronous
    exceptions masked, so an event is handed over whole or not at all: it
    must neither block nor throw (put the event on a queue). A recorder
    without a sink records as before.
* **A regression case cut while it replays is recorded** (breaking:
  `ReplayOutcome` gains `ReplayCut`). `replayCasesDL` marks the replay it
  is in (`beginReplay`); `closeCut` notes it among the replays as `cut`,
  with the steps it had made, and `RunTrace.cut` holds it (`replay k`).
* **A regression case is replayed once.** A replay QuickCheck discarded (a
  move that did not settle) was played again, up to ten times: the same
  case each time.
* `reached`: where a case stopped while it was open got to (its last step,
  and the move it was in).

## 0.5.0.0 -- 2026-11-17 (zenbridge #2730: a run cut, and a run's budgets)

* **A cut case is recorded** (breaking: `CaseOutcome` gains `Cut`,
  `RunTrace` gains `cut`). A run stopped while a case is open, by its time
  or allocation limit or its thread cancelled, never reaches QuickCheck's
  end-of-case callback, so the case used to vanish from the trace.
  `closeCut rec why`, called once the run has stopped, closes it from the
  steps already pushed: as `cut`, at its last step (the move it reached),
  its moves ending with the one it was in, its steps in `RunTrace.cut`.
* **Allocation budgets, a case's and a move's** (`Test.WebApi.Budget`).
  `withCaseBudget AllocBudget {perCase, perMove}` around the runner that
  plays a case arms GHC's allocation limit on the case's thread; each move,
  as it begins, gets its own budget or what the case has left, whichever is
  less. A case or move over budget gets `AllocationLimitExceeded`, which
  nothing on the way catches. It counts the case's own thread: a host that
  runs an application in process puts that work on a thread of its own.

## 0.4.0.0 -- 2026-11-16 (zenbridge #2714: a scenario's moves, stages and checks)

* **A fresh value is new each time it is drawn.** `FreshValue` begins a step
  of its own, so the session's one-token-per-label-per-step cache no longer
  hands a second draw of the same label the first draw's token (two things a
  move made in one case had one "fresh" PO).
* **`EffectCall` runs in the sessions** (breaking). Its effect is
  `LookUp -> WebApiSessions apps (Either Text res)`, was `IO`: a host's
  own step (a document built from a spec and uploaded, several calls) runs
  as the run's context. An `IO` effect lifts with `liftIO`.
* **A scenario's moves** (`Test.WebApi.Moves`). A move is one action by an
  actor, written as DL: its things picked by the stage they are predicted
  at (`pickAt`), a step that begins it (`MoveBegin`), its own steps, and a
  step that ends it (`MoveSettle`). `anyMoves n` draws moves one after
  another, `n` on average, each by its weight among the moves allowed at
  that point (quickcheck-dynamic's own weighted choice).
* **The prediction** (`Test.WebApi.Prediction`). `ApiState` gains
  `prediction`: the things a scenario tracks (`Thing`: its track, the stage
  it is predicted at, the moves made on it, the labels its draws gave, its
  value). A `Track` declares a kind of thing's stages, its refusal stages
  and the platform's answers, the paths it takes by itself; the first
  answer whose `when` holds is taken. A thing at a stage is also recorded
  under the class `track@stage`.
* **A move's end is judged against what the host observes.** The host
  settles what the move caused within the move's budget and observes it
  (`MoveHost`, in `WebApiGlobalStateModel`'s new `appMoveHost`;
  `defMoveHost` settles at once and observes nothing). The property's
  `Judge` then holds every thing against the observation: its observed
  stage against the predicted one, the checks at that stage, the checks
  after the move for the things it touched, and the checks across things.
  The host's own checks run too. A failure names the check and the thing.
* **Inconclusive.** A move that does not settle within its budget, or
  cannot be observed, stops its case: neither passed nor failed.
  QuickCheck discards the case. The trace says `inconclusive` and why
  (`CaseOutcome.Inconclusive`, `ReplayOutcome.ReplayInconclusive`,
  `StepRecord.inconclusive`).
* **Narrowing through the program** (`Test.WebApi.Replay.narrowThroughProgram`,
  used by `propDL` and `propDLTraced`). quickcheck-dynamic keeps a shorter case's own
  steps and checks them against the program only by `Eq`, which for a call
  compares its operation and label, so a step under a narrowed pick kept
  the request it was drawn with. Each shorter case is now made again from
  its picks through the program, as a regression case is replayed. Every
  pick is offered narrowed too: quickcheck-dynamic narrows a run of picks
  only from its first. A move is kept or dropped whole. `forAllDLRecorded`
  takes the narrowing as its first argument.
* A move's body reports what it gave (`MoveBody`: the values of the things
  it makes, the labels its draws said, and the variables those values use
  beyond their own, kept on the settle step, `MoveEnd.uses`, so narrowing
  never keeps a move whose things refer to a step it dropped).
* The trace: step kinds `begin` and `settle`; `StepRecord.inMove` (the move
  a step belongs to); `CheckRecord.subject` (the thing a check was about);
  a case's `moves`, and the move counts, list a scenario's moves rather
  than their steps.
* `AnyVal` moves to `Test.WebApi.Val` (still re-exported by
  `Test.WebApi.StateModel`).
* A test suite, `moves`: two moves against a toy platform that does not
  acknowledge a replacement 850.

## 0.3.0.0 -- 2026-11-16 (zenbridge #2713: regression cases, with exact replay)

* **A run's narrowed case, written out** (`Test.WebApi.Case`): the case
  quickcheck-dynamic drew, its picks and steps in order. A step the
  program writes is kept by its kind, trail and operation, and the replay
  makes it again from the program. A drawn step (`anyActions`) is kept by
  its operation, the positions its generation drew, and the earlier steps
  its request refers to. A fresh value is never kept: it is made again,
  and every step that shared it still shares it. The trace's
  `narrowed.case` and `first_failure.case` hold it, as JSON.
* **Replay** (`Test.WebApi.Replay`): `replayTest` walks the program's
  formula, giving each quantifier the case's next pick and checking each
  step against the case's next move. It says why when the program no
  longer plays the case: a move gone or changed, a pick of another type,
  a drawn move the state no longer offers. `replayCasesDL` plays each
  case once, before the property draws its own, and records how it fared
  (`RunTrace.replays`: passed, failed at a move, or `cant_replay` and why).
* `propDLTraced` records through `forAllDLRecorded`, quickcheck-dynamic's
  own generation and narrowing with each test handed to the property.
  It needs `runDL`, which byteally's quickcheck-dynamic 4.0.1.1 exports.
* Generation keeps the positions it draws (`ApiGenM`,
  `runApiGenMDrawing`), and can draw them again (`runApiGenMRedrawing`).
  A drawn action is stamped with its operation (`stampDrawn`).
  `WebApiGlobalStateModel` gains `appRedraw` (`noRedraw` for a model that
  never draws).
* `Val`: `varLeaves` and `repointVal`, the variables of a value by path;
  `GValRep` gains `gTraverseLeaves`.
* `Recorder`: `newRecorderFor` (the program's version and the property's
  name, for the cases it writes out), `beginCaseWith`, `takeSteps`,
  `noteReplay`, `stepsFailure`.

## 0.2.0.0 -- 2026-11-15 (zenbridge #2712: a run's trace)

* **A run's trace, as data** (`Test.WebApi.Trace`, qc-dynamic). A
  `Recorder` keeps one record per step a case played: the request as sent
  (fresh values filled, credentials masked, the body clipped), the answer as
  received (status, body, the step's value), every check by name with
  whether it held, the labels that held, the model after the step (each
  class with its values) and the stage before and after. For the run
  (`RunTrace`): a line per generated case and per narrowing try (`taken`
  when it still failed), the first failing case and the narrowed one in
  full, and the label and move counts over the generated cases; JSON in
  snake_case. `propDLTraced` records a property; the cases close through
  QuickCheck's own callbacks (`PostTest` after every test, narrowing tries
  included; `PostFinalFailure` on the narrowed case). `propDL` records
  nothing, as before.
* **Checks by name.** A step's postcondition is a list of named checks
  (`andCheck`; `andPostcondition` adds one named `postcondition`,
  `ensuresRefinement`/`refutesRefinement` add `ensures <n>`/`refutes <n>`).
  Every check runs and every failure is reported; it was the first only.
* **Labels** (`andClassify`): a step gives its case a label where a
  predicate holds, through QuickCheck's `classify`; a label never fails.
* **Where a step was written** (`setStep`, `StepInfo`): a rule's trail,
  summary and operation name, for the trace; it also sets the label.
  `EffectCall` carries one (a new field, before the variables).
* **A model's stages**: `WebApiGlobalStateModel` gains `appStageOf`
  (`noStage` for a model with none).
* `WebApiSessionsCxt` carries the recorder (`tracingCxt`).

## 0.1.0.0 -- YYYY-mm-dd

* First version. Released on an unsuspecting world.
