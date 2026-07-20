# Classifier eval mode

Research-team-only tool for validating the task classifier before the main wave.
It runs the **same classifier code the extension runs**, over a hand-labelled
fixture, and reports per-class precision/recall/F1 and a confusion matrix. It
never touches participant data and stores nothing.

Two jobs:

1. Validate the fine-tuned model's per-class behaviour (aggregate accuracy hides
   the category-level failures that bias the routing estimand).
2. Confirm the **quantized ONNX artefact reproduces the confusion matrix
   measured offline in PyTorch** — quantization can shift a few predictions, and
   this is where you confirm the on-device model is the one you evaluated.

## Running it

1. Build and load the extension (`docs/RUNBOOK.md`).
2. Open the eval page: `chrome-extension://<id>/eval.html`. (From
   `chrome://extensions`, "Inspect views" lists it, or navigate directly.)
3. Choose a classifier (`placeholder` or `onnx`), load a fixture, run.
4. Download CSV for the appendix exhibit.

## Fixture format

JSONL, one example per line:

```json
{"session": "p001-s1", "text": "fix the off-by-one in this loop", "label": "coding"}
{"session": "p001-s1", "text": "now add a test", "label": "coding"}
{"session": "p002-s1", "text": "summarise this paper", "label": "information_seeking"}
```

- `label` must be one of `TASK_LABELS` (`shared/src/taxonomy.ts`). A label
  outside the set is scored as its own row so you can see the fixture typo, not
  silently folded into another class.
- `session` groups prompts so the rolling label window is reconstructed
  correctly (see below). Use one session per participant-conversation.
- A sample fixture is in `docs/fixtures/sample-eval.jsonl`.

## Label-window reconstruction — the subtle part

The production classifier builds each prompt's context window from the
**predicted** labels of the preceding prompts. Training and eval build it from
the **gold** labels of the preceding prompts in the same session.

This asymmetry is deliberate and is the convention the fine-tuning protocol
uses. Eval mirrors training (gold-label windows) so that the number eval reports
is comparable to the offline test-set number. It is not identical to the
production self-conditioning regime; that gap is a known, documented property of
the design, not a bug. If you want to also estimate the production regime,
run a second pass conditioning on predicted labels — the metrics module is the
same; only the window-advance rule differs.

## The input-format contract

Both the extension and the offline training script must format the model input
identically, or field accuracy collapses silently and there is no stored text to
audit. The single source of truth is `shared/src/classifier-contract.ts`:

```
[CTX] <label> > <label> > <label> [PROMPT] <normalised, truncated prompt>
```

`npm run emit:contract` writes `shared/dist/classifier-contract.json`, which
pins the template, separators, truncation, tokenizer settings, label list, and
a set of **golden examples**. The training script (step 4 of the fine-tuning
protocol) reimplements `formatClassifierInput` in Python and asserts it
reproduces every golden example byte-for-byte. Do that assertion; it is the one
check that catches train/serve skew.

`GOLDEN_EXAMPLES` is also a unit test in `shared/src/contract.test.ts` — a change
to the format that would invalidate a trained model breaks that test.

## Dropping in the fine-tuned model

1. Export the fine-tuned encoder to ONNX and int8-quantize (HF Optimum). Layout:
   ```
   extension/assets/models/task-classifier/
     onnx/model_quantized.onnx
     config.json
     tokenizer.json
     tokenizer_config.json
     special_tokens_map.json
   extension/assets/ort/            # onnxruntime-web .wasm binaries
   ```
2. Set `params.classifierImpl = "onnx"` and confirm `params.modelAssetPath`
   points at `models/task-classifier` in the served config.
3. In eval mode, select `onnx`, load the participant-disjoint test fixture, and
   confirm the confusion matrix matches the offline PyTorch result within
   quantization tolerance.
4. Lock the taxonomy (`shared/src/taxonomy.ts`) and build for production.

## Pre-registration

Pre-register the accuracy / macro-F1 bar before looking at eval output. For any
category below bar: merge into a neighbour, collect more labels, or carry it as
measured-with-noise in the paper. The confusion matrix is an input to how much
you trust the routing finding, not just hygiene — systematic confusion between
two categories that map to different comparative-advantage patterns biases the
result, where random misclassification only attenuates it.
