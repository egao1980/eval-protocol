# eval-protocol

Lispy **CLOS** evaluation API for [cl-stack](https://github.com/egao1980/cl-stack) — versioned datasets, scorers, runs, promotion gates.

| System | Role | Repo |
|--------|------|------|
| `eval-protocol` (`stack-eval`) | Protocol / API (LLM-free) | this repo |
| `eval-protocol/judge` | `llm-judge-scorer` via `llm-protocol` | this repo |

```lisp
(asdf:load-system "eval-protocol")

(let* ((ds (stack-eval:make-eval-dataset
            :name "smoke"
            :cases (list (stack-eval:make-eval-case :input 2 :expected 4))))
       (run (stack-eval:run-eval ds (lambda (x) (* x 2)))))
  (stack-eval:eval-report run))
```

Scorer or target failure → `scorer-error` (`:cause`, `:case`, and `:scorer` when a scorer failed) with restarts `skip-case`, `retry-case`, `score-as-failure`. It is signalled from a `handler-bind`, so the debugger still sees the failing frames (0.3.1).

JSON (0.3.2): `eval-report` / `dump-dataset` / `load-dataset` with `:format :json` use json-protocol (its built-in backend unless the application selects another). A plist becomes an object, other lists arrays, so a JSON dump loads back with the same version hash. The judge parses its reply with json-protocol.

## Roles, trials, promotion (0.2.0)

Datasets and cases carry a role (`:train` `:dev` `:holdout`) plus lineage (`source`, `role`, parent dataset version). `add-case` of `:human-feedback` / `:production` cannot enter a `:holdout` split (`holdout-admission-error`; restart `force-holdout-admission` is explicit and named, default deny). `(dataset-split dataset :role :holdout)` and `(assert-no-holdout-overlap train holdout)` keep search/train data off the promotion holdout.

`run-paired-trials` runs N paired baseline/candidate evals; `paired-trial-gate-passes-p` / `assert-paired-trial-promote` refuse promote when `n` < min-sample or sign-test confidence is below the threshold.

Promotion stages are data: `:shadow` → `:canary` → `:promote`, plus `make-rollback-marker`.

## Calibration (0.3.0)

Calibration is empirical for `(backend, model-version, cohort, window)`. It is not a type.

Proper scores `brier-score` / `log-loss` consume a probability **mass** alist and a true outcome (binary `T`/`NIL` also match `:true`/`:false`). `reliability-bins` and `expected-calibration-error` take `(predicted-p-of-chosen . correct-p)` pairs — equal-width bins on `[0,1]`, with `1.0` in the last bin. `automation-at-budget` is the fraction of cases that can be auto-acted when we only act at `p_chosen >= t` and the error among acted cases stays `<= max-error` (lowest covering `t` that meets the budget; if several observed `t` induce that set, the highest is the cutoff).

`option-order-spread` and `isolation-delta` measure permute / packed-vs-separate stability. `make-drift-report` / `drift-report` compare Brier and ECE deltas vs a pinned baseline cohort.

Gates (both implement `gate-passes-p`):

- `calibration-gate` — candidate Brier and ECE must not worsen vs baseline by more than `:brier-delta` / `:ece-delta` (default 0)
- `option-order-gate` — max spread across options `<= :max-spread`

## Fitted maps and label-free checks (0.4.0)

Raw decision-model probabilities can be far off: of the pairs Jev scored above 0.9 in one relevance test, 66% were relevant, and a two-parameter map halved the ECE ([arXiv 2611.11480](https://arxiv.org/abs/2611.11480)). Fit on one split, measure on another, and store the numbers with the model version.

```lisp
(let ((map (stack-eval:fit-platt-map dev-predictions)))   ; (p . correct-p) pairs
  (stack-eval:calibrate map 0.9))                         ; the corrected p
;; platt-map-slope / platt-map-intercept, make-platt-map to store and rebuild

(stack-eval:temper-mass mass (stack-eval:fit-temperature items)) ; (mass . outcome) items
```

- `coherence-gap`: `|sum - 1|` over yes probabilities of statements of which exactly one is true (a statement and its negation, or a partition). Mean and maximum; needs no labels.
- `decision-flip-rate`: the fraction of questions whose winner changes between two results, e.g. one bundled request against one request per question. `isolation-delta` gives the size of the shift, this one says how often it matters.

The Jev/Kev `confidence` of a choice question is `choice-concentration` — `(pmax - 1/k) / (1 - 1/k)` — a **display** helper, never `P(correct)`. Gates read mass / Brier / ECE only (`concentration-as-accuracy-forbidden`).

```bash
sbcl --load examples/calibration.lisp
```

## License

MIT
