# Extraction test kit

Measures how well a language model turns free-text register entries into structured
disclosures (role, organisation, paid/unpaid, shares, holding company, dates), so models
and prompt changes can be compared on the same footing before anything goes to Wikidata.

## Files

| File | What it is |
|---|---|
| `testset.json` | 28 real blocks (one person × one section × one snapshot) from §2, §3, §4, §5 and §9, chosen to range from easy to hard |
| `gold.json` | Hand-made answer key: 91 disclosures |
| `prompt_v2.json`, `schema.json` | The previous prompt (no `body` field), kept for comparison. The current prompt is `wikidata/prompt/prompt_v3.json` |
| `run_eval.R` | Sends the test set to one model and caches each answer in `results/` |
| `score_eval.R` | Compares every cached run against the answer key and prints a table |
| `results/` | One folder per run (`<provider>__<model>__<prompt>`); `ollama__gemma3_4b__v2` is the local baseline |

Needs the R packages `data.table`, `httr2` and `jsonlite`. The runner uses the model and prompt from `wikidata/R/config.R` unless you pass others.

## Running

From the project root:

```sh
# OpenRouter: put OPENROUTER_API_KEY=sk-or-... in ~/.Renviron first (never in the repo)
Rscript wikidata/eval/run_eval.R                              # model and prompt from wikidata/R/config.R
Rscript wikidata/eval/run_eval.R google/gemma-4-31b-it:free   # another OpenRouter model

# Local Ollama
Rscript wikidata/eval/run_eval.R gemma3:4b ollama

# Score all runs; add part of a run name to list its individual errors
Rscript wikidata/eval/score_eval.R
Rscript wikidata/eval/score_eval.R nemotron
```

Copy the exact model ids from openrouter.ai. A run is 28 requests and OpenRouter allows
50 free requests per day (1,000 after a one-time $10 credit purchase). If the limit is hit,
the script stops; run the same command again later and it continues where it left off.

The script asks for strict JSON-schema output and falls back to plain JSON mode for models
that don't support it (shown in the `response_format` field of each result file).

## Reading the table

- **found**: answer-key disclosures the model found. Missed entries are the most dangerous error.
- **precision_pct**: share of the model's disclosures that match the key. Low = invented or wrongly split entries.
- **role, body, paid, shares, held_via**: correct / checked, among the found disclosures.
- **src_ok**: predictions whose `source_text` really occurs in the input.
- **num_bad**: share counts whose digits don't occur in the input (truncated or invented numbers).
- **s_block**: seconds per block.

Where the source is ambiguous the answer key accepts alternatives (`organisation_alt`), and
role/organisation are also compared with the body included, so runs from the older prompt
are scored fairly. Use the error list to see which disagreements are real.
