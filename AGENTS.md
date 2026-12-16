# Agent Instructions

Adapted from [mAI principles](https://github.com/jbkunst/mai-principles). These working principles apply throughout this R data project; the Ferrari-specific constraints below take precedence for model-history work.

## 1. Start simple. Stay simple.

- Use the smallest effective change. Check base R, the existing tidyverse packages, and relevant helpers under `R/` before adding custom code, dependencies, or infrastructure; consult authoritative documentation when uncertain.
- Preserve the script-based workflow and `renv` dependency management. Add abstractions or optimization only for a concrete need.
- For multi-stage work, state the input, essential transformations, and expected output; verify one representative end-to-end flow before expanding it.
- During requested reviews or simplification, identify unused or duplicated logic and evaluate supported native replacements. Verify behavior and compatibility before recommending modernization.

## 2. Understand before changing.

- Questions, reviews, and requests for options authorize analysis. Inspect the relevant scripts and data, recommend a concrete change, explain its impact and meaningful trade-offs, and wait for explicit approval to implement.
- Direct implementation requests authorize that scope; carry out routine steps without repeatedly asking permission. Editing, committing, pushing, publishing, and deploying are separate authorization scopes.
- Read the relevant instructions, inputs, and consumers before proposing changes. When debugging, test the most likely cause with the smallest useful check, then apply an authorized, targeted fix.

## 3. Optimize for understanding.

- Prefer clear R transformations and meaningful names over cleverness or premature optimization.
- Document inputs, outputs, assumptions, and non-obvious decisions. Comments should explain intent, especially historical interpretations, join keys, and the distinction between source facts and derived values.

## 4. Keep the scope tight.

- Keep changes local and reviewable; do not turn a focused task into a redesign, dependency update, or unrelated data refresh. Explain a proposed expansion before implementing it.
- Validate proportionally. For instruction-only edits, inspect the diff and preserve existing rules. For transformation changes, prefer a fast, self-contained check in a clean R session (`Rscript --vanilla`) using synthetic or local data and explicit assertions; add regression coverage for changed behavior or fixed bugs.
- Preserve useful existing checks. Introduce broader testing infrastructure or live integrations only when the changed behavior requires them; routine validation should not trigger scrapers or refresh external data.
- Document validation commands and their coverage, and distinguish verified behavior from remaining uncertainty. Follow the Ferrari rebuild workflow below when changing its historical inputs or enrichment logic.

## 5. Be decisive, not overwhelming.

- Give the best recommendation first and explain why. Mention alternatives only when they materially affect the decision.
- Exercise independent judgment: identify meaningful benefits, risks, assumptions, and trade-offs, and respectfully challenge weak reasoning. Do not invent objections or force a pros-and-cons list.
- Be concise and direct. Avoid automatic agreement, flattery, condescension, and routine menus of optional next steps.

## Collection 1:64 Workflow

Read [COLLECTION64.md](COLLECTION64.md) when working on the collection spreadsheet, its build scripts, or `outputs/html/collection64.html`. It contains the approved symmetric diagram, source links, refresh commands, and verification steps.

- `motorsport164` in Google Sheets records the user's collection; local race results under `data/endurance/` and `data/wrc/` supply the sporting context.
- `R/collection64.R` rebuilds both `90-*-collection64.R` branches and combines their CSV outputs. Sheet edits reach the HTML only after regeneration; correct the source rather than editing generated collection CSV/HTML files manually.
- Keep endurance and WRC as mirrored branches in the diagram, with the spreadsheet and unification centered. The approved layout uses columns `1-3-5`, then `2-4`, `2-4`, `3`, and `2-4`.
- Check unmatched Sheet records after a rebuild: the script reports them but still writes outputs. The WRC image helper reuses cached images; new searches require `SERPER_API_KEY`. Without a key or cached image, it warns and keeps the car without a photo, without caching that missing result. Never print or commit the key.
- `media164` and the `99-*` post analyses have separate workflows and are not inputs to this collection builder.

### Photo Sources and Automatic Lookup

- **Endurance:** the Racing Sports Cars scraper stores `thumb_url`, `photo_url` and `contributor` with the race data in `data/endurance/`. The collection builder reuses those references and prepares the image URL with its credit; it does not run a separate image search.
- **WRC:** the JUWRA CSVs in `data/wrc/` contain sporting results without photos. `R/wrc/90-wrc-collection64.R` calls `search_serper_real_image()`, which reuses `outputs/csv/wrc/serper_wrc_images.csv` or queries Serper and writes the search results to that cache automatically. Use plain search terms: the query with exclusions returned HTTP 400 on the free account ("Query pattern not allowed for free accounts."). The helper locally filters labels for paintings, illustrations, artwork, greeting cards and AI-generated images from cached and new results; still verify the selected car, race number and livery.
- For missing WRC photos, first diagnose the existing lookup and check `nzchar(Sys.getenv("SERPER_API_KEY"))` in the actual project R session, without exposing the key. Remember that `Rscript --vanilla` skips `.Renviron`; an empty variable there alone does not establish that the user's normal session lacks the key.
- The Serper cache is generated search data. Do not manually insert image URLs or assign search scores to bypass a missing key or failed lookup. Adding a collection entry should not require pasting image URLs into the cache or adding image columns to `motorsport164`. Use the existing automatic flow and report unresolved photos separately from missing collection entries.

#### Required Review of Serper Images

- Use Serper to obtain image candidates, then download or open the returned image itself for visual inspection. Review every newly selected image and any cached selection without a previous verification before reporting its photo as complete. Keep the existing automatic cache workflow.
- A search score, a working URL, a cached result or the exclusion filters do not establish authenticity or historical accuracy. Confirm that the image is a photograph of the real car, rather than an illustration, generated image, render, game screenshot or miniature.
- Check the car, race number, livery and event context against the intended year and entry. Inspect visible occupants, clothing and safety equipment for contextual inconsistencies: casual shirts, for example, warrant checking whether this is a competition, test, demonstration or promotional image. Clothing alone does not prove that a photo is fake or AI-generated.
- Cross-check the original source page and caption for the event, date and crew attribution; do not infer these solely from appearance or search keywords. Preserve the photographer's credit and keep the direct image URL separate from the source page. State the supporting source and any uncertainty when reporting verification.
- If authenticity, entry identity or event context remains unresolved, report the photo as pending or unverified and seek another candidate through Serper. A nonempty `photo_url` does not resolve a wrong or unverified selection. Never report an image as verified merely because it was downloaded or displayed in the HTML.

#### Serper API Key Setup

1. Sign in to the [Serper dashboard](https://serper.dev/dashboard) and copy the account's API key.
2. Open `.Renviron` in the repository root and paste the key between the quotes in `SERPER_API_KEY=""`. This local file is ignored by Git; never paste the real key into documentation, scripts, logs or chat.
3. Restart R from the project root, or load the file in the current project session with `readRenviron(".Renviron")`. Confirm only its presence with `nzchar(Sys.getenv("SERPER_API_KEY"))`; the result should be `TRUE`. Do not print `Sys.getenv("SERPER_API_KEY")` itself. `Rscript --vanilla` does not load `.Renviron` automatically.
4. Run `source("R/collection64.R")` in the project's `renv` environment to regenerate the combined CSV and HTML. These outputs include both collections, but Serper image searches apply only to WRC entries without cached results. Endurance reuses the Racing Sports Cars photo references already stored with its local race data. The WRC helper updates its cache automatically. When reporting a run, distinguish the total collection entries from the number of new WRC image searches. Recheck the generated HTML and report any remaining photo issues; a configured key alone does not prove that a search succeeded or selected the correct car.

### Required Collection Update Procedure

1. Read the current `motorsport164` list and its headers before editing. Match existing entries by event, year, race number and make; update an existing entry instead of adding a duplicate. Preserve the Sheet's formatting and constraints.
2. Apply the requested collection changes in Google Sheets. Confirm model identity, miniature manufacturer and ownership status (`own`, `exists_164_no_own` or `incoming`) against the user's instructions and verified evidence. Read back the changed cells.
3. For photo references, verify a direct image URL for the exact car, race number and livery, preserving photographer credit. Keep race-page evidence distinct from the image link.
4. Use the project's R environment and existing helpers. From the repository root, execute `source("R/collection64.R")`. This rebuilds both branches and generates the collection CSVs and HTML files; never assemble or patch these outputs manually.
5. Validate coverage against the **current Sheet list**, using its entry keys. Derive totals from that list on every run; never hard-code an expected collection size. Review `collection64_checks` and `collection64_sheet_checks`, check duplicate and unexpected output entries, and resolve or explicitly report discrepancies.
6. Verify the requested entries in both the generated CSV and the HTML's table data: one entry per key, correct identity, manufacturer, status and available photo. Check that the HTML's local assets are present. An incorporated car may still have a pending photo; report those conditions separately.
7. Deliver the generated `outputs/html/collection64.html` only after verifying the build. State that the existing code produced it, summarize coverage of the current list, and identify any remaining data or photo issues. Update this guide or `COLLECTION64.md` when the workflow changes.

Collection context verified on 2026-12-13: the Hyundai i20 N Rally1 Hybrid, Monte Carlo 2024, number 11, is already incorporated with status `incoming`; only its photo is pending. Recheck the current outputs before reporting this status in a later update.

## Analysis Scope

- The `99-*` scripts are specific analyses for posts. Review each against its intended question and inputs; do not assume they form a single pipeline or that one analysis must consume another's output.
- `R/cars/99-ferrari-past-model-enrichment.R` is a special analysis for grouping Ferrari models into families using characteristics such as seating configuration, body style, architecture, and role, with historical relationships and chronology. Its enriched output serves that analysis; a different analysis may use the original snapshot.

## Ferrari Historical Data Rules

These instructions apply to Ferrari model-history work in this repository.

### Historical Concepts

- Keep `source_year`, `history_year`, presentation, launch, production start, deliveries, competition season and production end distinct.
- Never infer a production interval solely from a Ferrari History Garage year.
- Each dataset row represents one atomic model. Normalize composite labels only when official evidence distinguishes the model identity; document example-level mechanical changes in notes.
- Do not create predecessor or successor links merely because models share a programme, market role, name, engine or styling theme.
- `main_family` describes the model's primary architecture and role. Do not move a model between families to make a lineage continuous.
- Use alternative relationships for legitimate cross-family continuity without overwriting the primary technical genealogy.

### Relationship Vocabulary

- `direct`: explicit commercial or generational replacement.
- `evolution`: substantial continuity of the same technical concept with an evolutionary update.
- `derivative`: parallel or later model based on a named base model.
- `spiritual_successor`: non-continuous conceptual inheritance supported by evidence.
- Blank: evidence is insufficient. A blank is preferable to an invented relationship.

`base_model` is independent from predecessor chronology. When both a road-car base and a programme predecessor matter, store the base as `derivative` and the programme connection as an alternative relationship.

### Source Priority

1. Ferrari official model pages and corporate releases.
2. Ferrari official historical material: History Garage and History Moments.
3. Ferrari official editorial history, including Magazine and Bloodlines articles.
4. Specialist automotive or motorsport sources.
5. Wikipedia only as a contrast or discovery aid.

Preserve source URLs by function rather than replacing one with another:

- `/auto/`: technical model identity and specifications.
- `/history/garage/`: Ferrari's curated chronological placement.
- `/history/moments/`: historical events, launches and explicit relationships.
- `/magazine/articles/` and Bloodlines: retrospective lineage and contextual evidence.

Record confidence, review status, review date and notes for manually curated facts. Flag genuinely unresolved interpretations with `human_decision_required`.

### History Garage

Maintain verified mappings in `data/cars/ferrari_manual/ferrari_history_correspondence.csv`.

Allowed `history_year_type` values are:

- `presentation`
- `launch`
- `production_start`
- `competition_season`
- `editorial_year`

Do not build or depend on a scraper when Ferrari or CloudFront blocks stable retrieval. Add mappings only after verifying the individual page or official Garage index. Leave `history_image_url` blank unless the asset URL itself has been verified and is sufficiently stable.

History correspondence approval is exact and manual. Do not use fuzzy matching. Pay particular attention to `340 America` / `342 America`, the `250` / `275` / `330` families, `312 P` / `312 PB`, `512 S` / `512 M` / `512 BB`, and `365 GTB4` / `365 GT4 BB`.

### Reproducible Workflow

1. Review `data/cars/ferrari_past_models.csv` as the upstream snapshot.
2. Edit manual facts in `data/cars/ferrari_manual/`. This folder contains production periods, genealogy evidence and History Garage correspondences.
3. Add explicit snapshot corrections or new models in `R/cars/99-ferrari-past-model-enrichment.R`.
4. Run:

   `Rscript --vanilla R/cars/99-ferrari-past-model-enrichment.R`

5. For consumers of this Ferrari family-history analysis, use `data/cars/ferrari_past_models_enriched.csv` as the single downstream table. Within this workflow, the other Ferrari CSV files are reproducible inputs, not competing outputs.

Never edit the enriched CSV as the sole or final source of a historical correction.
