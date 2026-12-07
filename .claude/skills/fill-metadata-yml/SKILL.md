---
name: fill-metadata-yml
description: Fill in the `unknown`/placeholder fields of a dataset's `data/<id>/metadata.yml` -- the `source` (primary/secondary_01/secondary_02... references), `contributors`, `dataset` description fields, and each entry's `entity_type`/`value_type`/`basis_of_value`/`methods` in the `traits:` block -- by matching the conventions already used across this repo's other `metadata.yml` files. Trigger phrase: the user typing "fill metadata.yml" or "fill in metadata" (ask which dataset if it isn't obvious from context), typically alongside a screenshot or pasted text of the paper's reference list. Does not touch `locations:` (see `fix-location-metadata`) or `substitutions:` (see `update-substitutions-file`) -- those are separate skills for separate sections of the same file.
---

# Fill metadata.yml

A dataset's `metadata.yml` usually starts life as a skeleton -- produced by
hand or by an earlier extraction step -- with real `data.csv` column names
already wired into `dataset:` (`taxon_name:`, `trait_name:`, `value:`,
`location_name:`) and a `traits:` entry per distinct trait already present
(one `var_in:` per unique value in the trait-name column), but everything
else still says `unknown`. This skill fills those fields in by pattern-
matching against the hundreds of already-curated `metadata.yml` files
already in `data/*/`, rather than inventing a schema from scratch.

## Step 0 -- find the file and confirm the trait list

**If `data/<id>/metadata.yml` doesn't exist yet, generate the skeleton with
`traits.build::metadata_create_template()` -- don't hand-author one by
copying another dataset's file.** That function is the schema's own source
of truth for field presence and order (it reads `get_schema()$metadata` and
writes fields in a fixed sequence), so it can't reproduce the kind of bug
hand-copying risks -- e.g. `read_metadata()` extracts `custom_R_code:` by
scanning raw lines from `  custom_R_code:` up to the next `  collection_date:`
line rather than through normal YAML parsing, so `collection_date:` *must*
immediately follow `custom_R_code:` with nothing in between, or that scan
swallows whatever field sits between them into the R code string and it
fails to `parse()`. Call it non-interactively from the repo root:

```r
traits.build::metadata_create_template(
  "<id>", skip_manual = FALSE,
  user_responses = list(
    data_is_long_format = TRUE/FALSE,
    taxon_name = "<data.csv column>", trait_name = "...", value = "...",  # long format only
    location_name = "<data.csv column>" (or NA), individual_id = NA,
    collection_date = "<a real range if known, else leave for Step 3>"
  )
)
```
(requires `data/<id>/data.csv` to already exist; `skip_manual = TRUE` skips
even this column-mapping step and leaves those fields `unknown` too, for
when you'd rather fill them by hand in Step 3.) The rest of this skill's
steps then fill in that skeleton's placeholder values -- they don't change
its field set or order.

Read the target `data/<id>/metadata.yml` and its sibling `data.csv`. Check
that every `var_in:` in the existing `traits:` block matches a distinct
value actually present in the trait-name column named in `dataset.trait_name`
-- if the skeleton predates a later edit to `data.csv` (a renamed/merged
trait column, an added trait), reconcile the list first.

**Long-format data.csv carrying candidate traits** (rows whose `trait` isn't
in `config/traits.yml` yet, typical of a `trait_data.csv` straight out of
`extract-paper-into-dataset-raw`): traits.build now accepts long-format data
whose unmapped trait rows have no `traits:` entry (traits.build commit 169b2e2,
"Accept unmapped traits in long-format datasets"), so leave those rows in --
no `dplyr::filter(trait %in% c(...))` in `custom_R_code` and no
`- var_in: <candidate> ... trait_name: .na` blocks. List the candidates in
`dataset.notes`, and when one is later added to traits.yml just add its
`traits:` entry. Unmapped rows still go through the context and location
checks, so every context value and `location_name` on a candidate row needs
an entry too (Lopresti_2023, 2026-10-25). The filters on older datasets
were removed in #886. If `dataset_test()` reports "traits - does not contain: <candidate>", the
installed traits.build lacks the change. As of 2026-11-03 it is still only on
the traits.build branch `long-format-unmapped-traits` (open PR #311), not on
develop, so reinstalling from develop doesn't help. Test with
`devtools::load_all("~/GitHub/traits.build")` on that branch until #311 merges.

## Step 1 -- source (primary / secondary_NN)

The user will usually hand you the reference list directly (pasted text, a
screenshot, or a paper PDF) rather than expect you to look it up. If not, **read
it from the dataset's PDF, which is always in one of two places** --
`~/GitHub/austraits.build/export/pdfs/` or
`~/OneDrive - UNSW/Documents/data_for_GitHub_repos/austraits.build/*processed pdfs/`
(literal `*` in the folder name; quote the path), named `<dataset_id>.pdf` with
`_SI` / `_tables` supplements. Check there before asking the user or searching
the web, including for the full citations of studies a compilation's
`source_id` values name; use Crossref only to confirm a DOI. Map it to
`source:` entries:

- `primary:` is whichever reference the user names as primary (ask if not
  said explicitly and more than one reference exists) -- typically the main
  paper the dataset is drawn from, or the most recent/complete one when a
  paper supersedes an earlier thesis.
  **A published paper always outranks a thesis** as primary reference and
  dataset id, unless the user says otherwise. That holds even when the data
  come from an unpublished thesis chapter and the paper is another chapter of
  the same PhD that only shares the study system. The thesis becomes a
  secondary reference (Reynolds_2022: chapter 5 ITS2 data under the Diversity
  and Distributions paper, thesis Reynolds_2019 secondary).
- Every other reference becomes `secondary_01:`, `secondary_02:`, ... in
  `data.csv` row-count order (whichever reference the most rows in the
  dataset actually cite gets the lower number) when the user hasn't said
  otherwise -- not necessarily chronological order.
- `bibtype: Article` fields: `key` (Lastname_Year, matching the dataset's own
  naming pattern -- check what other entries in this repo use for the same
  first-author-surname if the paper has been split/reused before), `year`,
  `author` (`Initial. Initial. Lastname` chained with `and`, matching the
  style already used across this repo -- grep a few existing `metadata.yml`
  `author:` fields for the exact convention rather than guessing), `title`
  (sentence case, never the journal's title case -- capitalise only the first
  word, proper nouns and genus names, e.g. `Adaptation in wood anatomical
  traits to temperature and precipitation--a common garden study`),
  `journal`, `volume`, `number`, `pages` (`start--end`, double-dash), `doi`.
- `bibtype: Thesis` fields instead: `author`, `year`, `title`, `institution`,
  `type:` (`PhD`/`Honours`/`Masters` -- infer from wording like "Doctor of
  Philosophy"). Grep `bibtype: Thesis` in `data/*/metadata.yml` for the exact
  field set before writing one from scratch.
- **For a dataset compiled from many original sources (a literature/database
  compilation, not one paper), use the real `dataset.source_id:` schema
  field** -- don't invent your own per-row citation-tracking column/scheme
  instead (e.g. don't label rows `secondary_01`/`secondary_02`; that's an
  internal YAML key, not a citation format, and traits.build won't recognise
  it as one). See Cornwell_2018, Kew_2019_3/_4, Davis_2026, Choat_2012 for
  the working pattern: `dataset: source_id: source_id` points at a data.csv
  column holding an `author_year`-style value per row -- disambiguated with a
  trailing `_1`/`_2`/... where the same first author has more than one
  compiled source in the same year. A row citing several sources gets their
  keys space-delimited, in the order the source lists them (e.g.
  `FloraBase_2026 Mucina_2026`) -- the traits.build workflow is being
  extended to handle multiple space-delimited source_ids (Mucina_2026).
  Older datasets joined them with `"; "`; don't copy that.
  **Write `source_id` into data.csv as a real column -- don't build it in
  `custom_R_code`.** Older datasets (Kew_2019_3's
  `ifelse(stringr::str_detect(...))` chain) derive it at build time, but the
  user has asked for the curator's per-row source attribution to live in
  data.csv itself, not as a long pattern-matching block in metadata.yml.
  The same applies to a per-row date column derived from the sources (e.g.
  `collection_date` set to each source's publication year, or a
  `min/max` year range for a multi-source row), with `dataset:
  collection_date:` pointing at that column. Work the values out once with
  a throwaway script, then **append** them as new trailing columns, keeping
  every original column byte-identical to the raw source file. Do this by
  appending to the raw file's text lines (after confirming no field contains
  an embedded newline, so line count = rows + 1) -- don't round-trip through
  `read_csv_char()`/`write_csv()`, which silently trims whitespace inside
  values (a trailing space in a species name, for example) and so changes
  the raw columns. Check afterwards that the original columns still match
  the raw file exactly (`identical()` on the two files read with
  `colClasses = "character"`). Filtering or blanking values (e.g. removing
  data already in AusTraits under another dataset) still belongs in
  `custom_R_code` -- only these attribution/date columns go into data.csv.
  The one exception is marking duplicates: add an `omit_duplicate` column to
  data.csv holding the dataset_id that already has the value (e.g.
  `Richards_2008`), blank otherwise, and filter `is.na(omit_duplicate)` in
  `custom_R_code`. That one column records both that a row is a duplicate
  and where the data live (Judd_1996).
  **When a whole source is already in AusTraits as its own dataset**, don't
  add `omit_duplicate`: `source_id` already says where every row's data live.
  Filter on it in `custom_R_code` instead, e.g.
  `dplyr::filter(!source_id %in% c("Cernusak_2011", "Givnish_2014"))`. Keep
  `omit_duplicate` for scattered species x trait duplicates within a source
  (Alam_2026).
  **Keep the duplicate in whichever dataset gives more detail**, not
  automatically in the older one. When an existing compilation (Brown_1997)
  holds the same observations as the new dataset but the new one adds evidence
  (pollen loads, a corrected identification), filter the records from the
  compilation's `custom_R_code` instead (match on its own reference number,
  site and date), copy any sites and dates the compilation had into the new
  dataset, and drop the compilation's locations that are left unused
  (Lamont_2026). An author's own compilation of their records wins over a
  third-party compilation of the same records (Lamont_2026 over Elliott_2026).
  **Only call records duplicates on evidence that they are the same
  observations** (same study, site and date), never on the same plant, visitor
  and authors alone. A 1986 report and a 1997 thesis on the same species are
  separate studies (Lamont_2026: "those are 10 years apart - why assume those
  aren't separate studies?").
  For sources promoted to a formal `secondary_NN`
  entry (see the >~50-observations-worth-a-citation judgement call above),
  `source_id` must exactly equal that reference's `key:` (e.g. `Bernhardt_1987`)
  so traits.build can cross-reference them; for every other source it should
  still be a real `author_year` value if derivable, not the raw internal
  Dataset_ID -- that keeps every record traceable back to its original source
  even without a formal citation entry.
  **`source_id` is the study that first published the data, not the file you
  took the numbers from.** Values a study showed only in a figure, or printed
  wrongly in a table, and that you transcribed from a later paper's data file,
  still have the original study as their source; say where the numbers were
  read from in the row's notes/`source_section`. Givnish_2014's LMA was taken
  from Alam et al. (2026) Dryad but is shown in Givnish's Fig. 7, so its
  source is Givnish_2014. A paper that only describes the sampling (Cheesman_2017
  for Alam_2026's NE-QLD trees) is a secondary reference, never a source_id;
  traits.build will soon separate data sources from secondary references.

## Step 2 -- contributors

`data_collectors:` is one entry per distinct author across the references
you just added (dedupe reused authors across primary/secondary), each with
`last_name`, `given_name`, `ORCID:` and `affiliation:`. When the source only
gave you initials (`AL Ritchie`, `KM Frick`), expanding to a full given name
from general knowledge of the field is a guess, not a fact -- verify it (see
below) before writing it in, and say so plainly in your report back and put
a `questions:` entry (Step 6) if you're still not confident, rather than
presenting it as verified. Don't guess at "Kingsley" for an initial like `KM`
without checking -- an initial can expand to a name you wouldn't predict
(e.g. `KM Frick` is Karen, not Kingsley).

`affiliation:` is only ever one affiliation -- when the byline gives an
author several (superscripts `1,2`), write just the first one listed; never
join several with semicolons.

**Before writing `unknown`/`.na.character` for an ORCID or affiliation,
actually check two places, in this order:**

1. **This repo first.** `grep -rn "last_name: <Surname>" data/*/metadata.yml`
   -- if this exact person already has a `metadata.yml` entry elsewhere (a
   frequent collaborator will), reuse their `ORCID:` and `affiliation:`
   verbatim rather than re-deriving them. This is the highest-confidence
   source since it's already been vetted once.
2. **The open web**, if step 1 finds nothing: the paper's own byline (often
   lists ORCID iDs and affiliations directly -- try fetching an open-access
   copy, e.g. a PMC/PubMed Central mirror, since a Wiley/Elsevier publisher
   page will usually 403 on a plain fetch), the public ORCID registry
   (`https://pub.orcid.org/v3.0/<orcid-id>/person` and `.../works` are plain
   JSON and don't need auth -- cross-check the `works` list actually includes
   the paper in question before trusting a name match, since common names
   collide), or an institutional profile page (a university research
   repository listing usually states current ORCID/affiliation directly).

Only fall back to `.na.character` (the dominant convention in this repo --
grep `ORCID:` across `data/*/metadata.yml` to confirm before using a
different placeholder) for ORCID, or `unknown` for affiliation, once both of
those come up empty -- and say in your report that you checked and found
nothing, not just that you defaulted to unknown. Leave `dataset_curators:`
as the skeleton already has it, unless the user says otherwise. When there
are no assistants, delete the `assistants:` line entirely (`dataset_test()`
rejects `assistants: .na` as logical, not character).

## Step 3 -- dataset section

Fill `description:`, `basis_of_record:`, `life_stage:`, `sampling_strategy:`,
`original_file:`, `notes:`. Grep a handful of `data/*/metadata.yml` files for
these exact field names first -- `basis_of_record:` and similar fields draw
from a small controlled set of strings (`field`, `lab`, `literature`,
`preserved_specimen`, `captive_cultivated`, `field_experiment`, ...) that's
cheaper to grep than to recall.

**When material mixes sources (natural stands, arboreta, glasshouse), derive
`basis_of_record` per record** in `raw/extra_R_code_<id>.R` (written into data.csv so the values sit beside the data) from the source's own
collection/provenance codes (`basis_of_record: basis_of_record` in `dataset:`),
never as a blanket dataset-level value (Hallam_1970). A plant is either planted
or wild-growing, so each record is `field` or `captive_cultivated`, never
`field captive_cultivated`. A value pooled across wild and planted plants is
`field` if any wild-growing population contributed, and `captive_cultivated`
only when all the material was planted (Lopresti_2023).
Plants in towns, suburbs, parks, gardens, yards, streets and on private
properties are `captive_cultivated`, not `field` -- "they certainly aren't
wild-growing plants" (Dorey_2021, flame trees in towns and parks). Keep `field`
for weeds growing there and for national or conservation parks.
`captive_cultivated` is for plants growing in arboreta, botanic gardens,
plantations or glasshouses. Lab experiments on harvested material, such as
seed bank germination and viability trials, are `lab` (seed bank datasets,
2026-11-10).

**Map categorical values with `substitutions:`, not in data.csv.** For an
extraction's long-format data.csv, set `dataset: value: trait_value` (the
source's own snake_case terms, e.g. `almost_complete`, `non_glaucous`) and add
one substitution per source term -> AusTraits value(s). `trait_value_clean`
stays in data.csv as the curator's reference but isn't the build column
(Hallam_1970).

**One column feeding two traits needs a copy of the column.** Two `traits:`
entries with the same `var_in` don't work: both become the first trait and
every value is doubled. Copy the column in `custom_R_code`
(`dplyr::mutate(stem_growth_habit = LifeForm)`), map the copy, and substitute
the values that belong to the other trait to `.na`. A life form of
"groundcover" is `stem_growth_habit: prostrate` (Chu_2022).

**Never filter out categorical values just because they don't map** to
`allowed_values_levels`. Let them reach traits.build so they land in
`excluded_data` as "Unsupported trait value" and stay visible; raise them as
a `questions:` entry instead.

**`description:` is a one-sentence statement of the study's motivation --
what the researchers were trying to learn -- in your own words, not
verbatim, and not a summary of what data/traits happen to be included.**
"We measured leaf delta13C and delta18O in parasites and their hosts..." is
wrong -- that's what they *did* and *have data for*, not what they were
*trying to find out*. Pull the actual research question from the paper's
Introduction/Abstract (often stated near the end of the Introduction, e.g.
"we used X to make inferences about Y") and phrase it as a `to <verb> ...`
or `whether ...` sentence naming the actual question, not the dataset's
contents.

**`sampling_strategy:` is a verbatim quote from the primary manuscript's own
Methods section, not a paraphrase -- and should cover the full field-collection
protocol, not just the site/species-selection paragraph.** Fetch the paper
(an open-access mirror -- PMC is usually fetchable even when the publisher's
own page 403s) and pull every paragraph describing how the data were
collected in the field (site/species selection rationale, collection
dates, what counted as one sample/observation, per-group collection
protocol when it differs, storage/timing details like "leaf water sampling
took place between 1100 and 1600 hours") word for word, quoted, concatenated
in the order the manuscript presents them -- rather than summarising it in
your own words, and rather than stopping after the first relevant paragraph
when a later one (e.g. covering the second of two collection trips, or a
sample-storage step) is just as much a sampling protocol as the first.
A `: ` inside the quoted text may (and preferably should) be changed to `, `
so the value stays an unquoted YAML scalar -- the user prefers this to
single-quoting the whole field just to keep the colon (DrewSmythe_2023).
Always quote the overall study-setting paragraph whole (study scope, species
counts, region, dates, sites), even in a multi-taxon paper where it also
mentions animals -- don't pick out only the plant sentence. Sentences that
only describe how non-plant taxa were sampled (bird body patches, butterfly
wing sides) may be dropped, marked with `[...]` (Dalrymple_2015). A
paraphrase, or a partial quote that leaves out a still-relevant protocol
paragraph, doesn't meet the bar. If the primary reference doesn't describe
the specific data in `data.csv` (e.g. a dataset merges records that actually
come from a secondary reference's methodology instead), say so explicitly
and quote from whichever reference actually describes it, naming which one
in the text (`Verbatim from <key>, section N.N <heading>: "..."`). If every
relevant reference is paywalled and unreachable, don't paraphrase from memory
or guess -- write what's known plus a `questions:` entry (Step 6) asking the
curator to supply the verbatim text if they have access. `description:` can
still be your own summary; only `sampling_strategy:` (and, by the same logic,
each trait's `methods:` in Step 4 below) needs to be verbatim.
A review or synthesis paper with no Methods section still gets verbatim text.
Quote the paragraph stating its scope and region, its data-availability
statement, and the header of the data table itself. Never fall back to a
single abstract sentence (Lamont_2026: "Are you using your skills???").

**Verbatim still means removing in-text citation markers.** Remove numbered
reference markers and superscripts, which `pdftotext` flattens onto the
preceding word (e.g. `wide home ranges54–63` → `wide home ranges`, `Trifolium
repens53` → `Trifolium repens`, `similar field studies67,68` → `similar field
studies`). Also remove soft hyphens and other stray PDF characters. Leave
everything else word for word. Keep author–year citations (`(Smith et al.
2010)`) and figure, table and supplement references (`(Fig. 6)`,
`(Supplementary information)`), because those are part of the sentence.
Check for digits stuck onto the ends of words before writing the field.

**If `custom_R_code:` is present, `collection_date:` must be the very next
`dataset:` field, with nothing between them.** `traits.build:::read_metadata()`
extracts `custom_R_code` (which can span many lines, including lines that
look like `key: value`) with a hardcoded line-range hack: it finds the line
matching `  custom_R_code:` and the line matching `  collection_date:` and
takes everything between as the code text -- it does not use the YAML
parser's own value for this field. Reordering `dataset:` so anything
(`taxon_name:`, `location_name:`, ...) sits between them makes that scan
swallow those lines into the R code string, which then fails to `parse()`
with a confusing error pointing at unrelated trailing text -- not a hint
about which field actually moved. Keep the order `custom_R_code:` (if
present) immediately followed by `collection_date:`, then the rest.

**`custom_R_code:` filters; it doesn't build the data.** When the build
columns need more than a filter or a couple of mutates (cleaning taxon or
visitor names, `case_when` trait mapping, adding plant-level rows), do it all
in `raw/extra_R_code_<id>.R`. That script writes the derived columns into
data.csv beside the author's original columns. custom_R_code then keeps only
row filtering such as `dplyr::distinct()`. Substitutions are the better
alternative when the number of distinct source values is small (Lamont_2026).

**Lay `custom_R_code:` out as indented, readable R code.** Open the quote on
the `custom_R_code: '` line, then put `data |>` on its own line and each
piped call on its own line indented beneath it, with long argument lists
(e.g. the trait vector in a `dplyr::filter(trait %in% c(...))`) broken over
several indented lines and the closing `'` on its own line. Never write it as
one long run-on string wrapped at the YAML line width
(`custom_R_code: ' data |> dplyr::filter(trait %in% c("a", "b",` ...) --
it builds, but a curator can't read or edit it. Write the block by hand with
Write/Edit, never through a YAML dumper (`yaml.dump`/`write_yaml`), which
refolds it into that run-on form. Tasker_2026 is the worked example:
```yaml
  custom_R_code: '
    data |>
      dplyr::filter(
        trait %in% c(
          "plant_growth_form", "plant_height", "resprouting_capacity",
          "post_fire_recruitment", "seedbank_location"
        )
      ) |>
      dplyr::mutate(
        replicates = dplyr::if_else(entity_type == "individual", "1", replicates)
      )
    '
```
The layout is purely for people: the build collapses all whitespace anyway
(see below), which is also why the gotchas below still apply.

**`custom_R_code:` can never contain an R `#` comment, needs its apostrophes
doubled, and needs an explicit `;` between top-level statements written on
separate lines.** Three separate gotchas, all stemming from the same
mechanism and all easy to hit when writing or editing this field:
- `traits.build:::process_custom_code()` collapses *all* whitespace in the
  extracted code -- including real newlines -- down to single spaces before
  calling `parse()`. That means the multi-line code you wrote ends up as one
  long line at build time, so an R `#` comment silently swallows every mutate
  argument that followed it on the lines below, and the code fails to parse
  with an error that looks unrelated to the actual cause (e.g. "unexpected end
  of input" pointing at the last line). Put any explanation in that trait's
  `methods:` or the dataset's `notes:` instead -- never as a `#` comment inside
  `custom_R_code:`.
- The same newline-collapsing means that **two separate top-level statements
  written on their own lines** (e.g. defining a lookup vector/helper on one
  line, then piping `data |> ...` on the next) **silently merge onto one line
  with only a space between them once collapsed** -- which is invalid R (you
  can't write `x <- 1 y <- 2` without a `;` or real newline between them).
  The parse error this produces ("unexpected symbol") points at a position
  deep in the flattened one-line text with no obvious connection to the
  actual cause. If `custom_R_code:` needs to define something before the
  `data |> ...` pipe (e.g. a named lookup vector for a `dplyr::recode()`/
  `case_when()`-style join), end that definition with an explicit `;` before
  the pipe starts.
- The field is a single-quoted YAML scalar, where the *only* escape is
  doubling a literal `'` (`''`) -- a stray apostrophe (e.g. writing "the
  paper's units" in explanatory text you left inside the block) closes the
  string early and breaks the YAML parse with a confusing "did not find
  expected key" error several lines later. Easiest fix: don't put prose with
  apostrophes inside `custom_R_code:` at all.

`collection_date:` -- fill with the actual date/date-range stated in the
paper's Methods rather than leaving it `unknown`, formatted `yyyy-mm/yyyy-mm`
(single slash, no dashes) for a range spanning the full period of study --
this is the convention the vast majority of existing `metadata.yml` files in
this repo already use (confirmed by grepping `collection_date:` across
`data/*/metadata.yml`), e.g. a paper stating "sampling took place ... December
2001 ... and again ... February 2002" becomes `2001-12/2002-02`. A single
date can stay `yyyy-mm-dd`, or just `yyyy` if that's all the paper gives.
When the paper states no sampling date, use the plain publication year (e.g.
`2006`), not the received/submitted year -- it is a little later than the real
sampling, but easier to standardise (Warwick_2017). Not `unknown/2006` (fails
the date parser) and not `.na/2006` (the `.na` adds nothing) (Fernando_2006). Don't guess a
more precise date than the paper supports. When `data.csv` has a column giving each record's own date (varies
row to row, e.g. four seasonal gas-exchange visits, or per-specimen collection
dates), set `collection_date:` to that column's name instead of a fixed range
-- `traits.build` resolves it as a column reference when it matches one (see
e.g. `Arnold_2021`'s `collection_date: Date`, `ANBG_2019`'s `collection_date:
gathering_date`).

**`collection_date` is when the trait data were collected, not when the
material was gathered.** For a study measuring herbarium specimens (leaf
anatomy, morphology from vouchers), the date is when the measurements were
made -- Johnson_1980 is `collection_date: 1980` -- not a range spanning the
specimens' own collection dates (an invented `1834/1978` was wrong). A
constant date goes straight in `dataset: collection_date:`; only add a
data.csv column when it genuinely varies by row.

**A per-record date is `collection_date:`, not a `temporal_context`.** Only
model something as a `category: temporal_context` in `contexts:` when it adds
meaning *beyond* the date itself -- e.g. the paper stratifies sampling into
"dry season" vs "wet season" and that classification, not the specific
date, is what the analysis actually uses. A raw column that's just a season
label standing in for a specific date/period ("September 1995", "January
1996", ...) is a date, however it's spelled -- convert it to a real
`yyyy-mm`-ish value in `data.csv` and point `collection_date:` at that column,
rather than registering it as a context.

**A context value's `description` says only what the context means**
(`trees just within the waterline, inundated for around 4 days at sampling`).
Don't repeat which study it comes from (that is `source_id`/`dataset_id`) or
the sampling date (that is `collection_date`); database users don't want the
same information several times. Keep `value:` short (`not inundated`,
`post-flood`) and the description lowercase. When a long raw string is
recoded, list `find:` before `value:` (Fernando_2021).

**Keep contexts few.** Map the visitor taxon name, visitor counts on the
visitor's own record, foraging behaviour, treatments, and fire history,
severity and intensity. Leave site and community measures unmapped in
data.csv, with one line in `notes:`, even when the authors analyse a trait
against them. Examples: pollinator presence or counts on transects, flower
counts of co-flowering or model plants, plant density per quadrat, visits
per trial. The user: "We don't want so many contexts people don't bother to
look at the data" (Scaccabarozzi_2018, 2020).

**Constant contexts are normally dropped, but fire contexts are the
exception.** A column with one value on every row is usually not a context;
state it in `sampling_strategy` or `methods:` instead. Fire history (time
since fire, prior fire interval, fire season), fire severity and fire
intensity are always mapped as `contexts:` (`category: plot_context`), even
when every record shares the same value (Harvey_2017: `fire intensity` =
`moderate to high intensity` throughout). These are key contextual values
for fire-response traits, and they let users compare records across
datasets. Datasets that mirror a data portal (the AVSB seed bank datasets) also
keep the portal's fields as contexts even when constant, so they match the
portal (storage seed bank, storage temperature, form in storage).

**Specimen vouchers, tag numbers and similar per-individual codes go in the
`identifiers:` block, never in `entity_context`.** Keep them in a plain
data.csv column (e.g. `voucher`), derive `individual_id` from the same column
in `custom_R_code`, and declare one `identifiers:` entry per holding
institution (split the column in `custom_R_code` if specimens sit in
different herbaria -- Johnson_1980 has `voucher_L` / `voucher_UWC`):
```yaml
identifiers:
- var_in: voucher_L
  identifier_type: recordNumber
  institution_code: Rijksherbarium, Leiden (L)
```
`identifier_type` is open-ended, even though traits.build's schema lists only
a few values. Use the fitting DarwinCore term (`recordNumber` for a
collector's number such as "Constable 16298", `catalogNumber` for a herbarium
accession number), or a descriptive type for things like a researcher's tree
tags that link the same individuals across several studies (that use case is
why the field is open). Blank values are dropped from the identifiers table
automatically, so rows without a voucher (population/species summaries) need
no special handling. See also Schulze_2014 and AVH_2026.

**When one paper reports the same trait for the same specimen in more than
one place** (a table and the text, or two tables) with slightly different
values, don't keep both behind a "data source" `method_context` -- a curator
reading the output sees duplicates. Rank the sources in `custom_R_code` and
keep only the highest-ranked row per entity and trait:
```r
dplyr::mutate(source_rank = dplyr::case_when(grepl("^Table 1", source_section) ~ 1, grepl("^Table 2", source_section) ~ 2, TRUE ~ 3)) |>
dplyr::group_by(taxon_name, entity_type, voucher, trait, value_type, context) |>
dplyr::filter(source_rank == min(source_rank)) |>
dplyr::ungroup()
```
Confirm the precedence order with the user (Johnson_1980: Table 1 > Table 2 >
species descriptions > Results text). The dropped values stay in
`raw/trait_data.csv` with their notes.

**`taxonomic_updates:` stays `.na` in a new metadata.yml -- the user runs
APCalign and fills it themselves.** The traits.build workflow already updates
synonyms to the currently accepted name (via `config/taxon_list.csv`), so an
outdated-but-valid name such as *Leptospermum attenuatum* (now *L.
trinervium*) needs no entry. A `taxonomic_updates` entry is only needed when
an original name is misspelt relative to any name ever used, i.e. it doesn't
exactly match an APC/APNI canonical name -- but the user adds those too,
through their standard APCalign workflow. That includes obvious typos
(Chu_2025: a `Spyridium halmotrianum` -> `halmaturinum` entry I added was
rejected). Never hand-write entries, never run
the alignment and paste the results in, and never edit `taxon_name` in
data.csv. Do flag likely APCalign pitfalls as a `questions:` entry, e.g. a
non-Australian taxon that would fuzzy-match to the wrong Australian species
(Bornean *L. recurvum* -> *L. retusum*).

**Map `measurement_remarks:` only when a specific record's value is known
to be atypical** -- e.g. measured on regrowth after fire, or from a single
damaged specimen -- as a short phrase on those rows only. Default to no
mapping. Everything else has a better home, and repeating it per row bloats
the database: sites pooled into a metapopulation mean are listed once in the
location's `georeference remarks`; where in the paper a value came from stays
in data.csv's `source_section` (unmapped); unit reinterpretations, typos and
protocol detail go in `notes:`, `methods:` or `questions:`; a value measured
in another study is recorded through `source_id` (DeSmedt_2018). The one
exception is collector credit: the AVSB seed bank datasets map
`measurement_remarks` = "Collector: <name>" on every record, because the
contributors want their collectors credited.

Use `notes:` to record anything a later curator should know about how
`data.csv` was derived (disambiguated location names, derived/matched
columns, judgement calls) -- especially anything already flagged in a prior
step's chat report when converting the raw file. Leave out what follows from
the normal rules or is already said elsewhere: a description of the source
tables (that's `original_file`), or "each record gives a row mapped to the most
specific flower_visitor level" (Dorey_2021: "you're just following 'normal'
rules, right?").

**Never annotate a field's own content with what kind of field it is or where
it came from** -- e.g. don't append `(Materials and methods, verbatim)` or
`(Abstract, verbatim)` to a `sampling_strategy:`/`methods:`/`description:`
value. Whether a field is verbatim-quoted or your own summary is defined by
this skill and the database schema, not by text inside the field itself; if
provenance needs recording for a curator's benefit, say it in the chat report
or a `questions:` entry (Step 6), never inline in the value.

**This means no "Verbatim from ... Methods > 'Section heading':" preamble, no
section-heading labels stitched into the quote, and no inline caveat sentence
appended after it.** A `methods:`/`sampling_strategy:` value that needs to be
verbatim gets the manuscript's own sentences and nothing else -- paste the
text, don't narrate that you pasted it. Concretely, this:

```
methods: 'Verbatim from Smith et al. (2023), Methods > Data collection >
  "Gas exchange": "During the first two harvests, we measured Aarea,
  Amass, and gs..." NB this data-file description labels Jmax.mass as a
  carboxylation rate, which is conventionally Vcmax -- possibly a
  labelling swap; flagged, not corrected, in questions below.'
```

is wrong twice over: the `Verbatim from ... "Gas exchange":` preamble
announces the field's own provenance inline (forbidden above), and the `NB
...` sentence is a curator-facing caveat sitting in a field a database
consumer will read as the measurement method. The fix moves the caveat to a
`questions:` entry and leaves the field as just the manuscript's sentences:

```
methods: During the first two harvests, we measured Aarea, Amass, and gs
  until they stabilized on one fully expanded leaf on each focal plant
  using an LI-6400XT system (LI-COR, Lincoln, NE)...
questions:
  question4: The source data file's trait.description for Jmax.mass/
    Vcmax.mass appear swapped (Jmax.mass is described as a carboxylation
    rate, conventionally Vcmax) -- worth confirming which data.csv column
    is really Jmax vs Vcmax before trusting it.
```

`notes:` and `questions:` are the *only* places curator-facing commentary
belongs -- not `description:`, not `sampling_strategy:`, not any trait's
`methods:`. This repo's `metadata.yml` is a professional, published data
artifact, not a running commentary on how it was assembled; a field a
database consumer reads as scientific content should contain only that
content.

## Step 4 -- per-trait entity_type / value_type / basis_of_value / methods

For each `traits:` entry, fill:

- `unit_in:` -- for a numeric trait, **the raw/source unit, as the source
  reports it -- never a unit you've already converted the values to.** Map
  `var_in:` straight at the raw data.csv column and let `traits.build`'s own
  conversion pipeline (`config/unit_conversions.csv`, a lookup table of
  `unit_from,unit_to,function` rows -- `function` can be a reciprocal, e.g.
  `cm2/g,g/m2,10000/x`, not just a linear scale) do the conversion, rather
  than pre-computing the target-unit value yourself in `custom_R_code` and
  then declaring `unit_in:` as the *already-converted* unit. **If the build
  fails with "Missing unit conversion," the fix is almost always to add the
  missing row to `config/unit_conversions.csv`** (it's a shared, repo-wide
  resource -- adding `um/mm2,mm/mm2,x*0.001` there benefits every future
  dataset reporting vein density in um/mm2, not just this one), not to work
  around it privately in this dataset's `custom_R_code`. Reserve
  `custom_R_code` value transforms for things unit conversion genuinely can't
  express (e.g. undoing an analysis-scale transform the source itself applied,
  like a log/sqrt back-transform) -- a straight unit conversion, including a
  reciprocal, belongs in the shared table. `unit_in: .na` for a categorical
  trait (no unit).
- `trait_name:` -- matches `var_in:` exactly for a trait that needs no
  renaming.
- `entity_type:` -- **`species` is only correct for a value drawn from a
  species-level taxonomic description (a flora, an expert score) or a
  categorical trait that never varies within a species (a fixed
  characteristic).** Any numeric trait value from an experiment or field
  sampling -- a measurement on a real plant at a real time/place, even after
  averaging replicate individuals into a taxon mean -- is `population` (the
  common case: each record ties to a specific site/accession/common-garden,
  even a single-site study) or `individual` (the record is of one physically
  identified plant, typically photograph-based visitor/vector records).
  A categorical trait a field study scores for its sampled plants (e.g. a
  growth-form column in the species table) is also `population`, so it stays
  linked to the site; if a taxon was sampled at several sites, keep it at one
  site chosen by a consistent rule (Griffith_2015).
  Calling population-level field data `species` just because there's only
  one site, or because the sampling design feels species-centric, is a real
  mistake with a **silent, non-cosmetic build consequence**: `traits.build`'s
  `dataset_process()` sets `location_id` to `NA` for every row with
  `entity_type == "species"`, by design (species-level values are treated as
  location-independent). The `locations:` block can be completely correct
  and the build can succeed with zero errors or warnings while every trait
  value's location link is silently dropped -- this has happened twice in
  this skill's own worked examples, caught only by explicitly checking
  `unique(result$traits$location_id)` after a build, never by the build
  itself. Grep a few `metadata.yml` files that already use the same `var_in:`
  trait for precedent, but if in doubt, ask "did a real measurement happen
  here" -- if yes, it's `population`/`individual`, not `species`.
- `value_type: mode` for a categorical trait recorded as a single label per
  entity (the overwhelming majority case for `flower_visitor`/
  `pollination_vector_known`/`pollination_vector_possible`-style traits).
- **Never map a dispersion column (SD, SE, CI, variance) as a trait entry** --
  no `value_type: standard_deviation`/`standard_error` entries. Keep those
  columns in `data.csv` (beside their mean column, e.g. `oil_yield` /
  `oil_yield_SD`) so they're available in future, but leave them unmapped in
  `traits:`. Only the mean (or raw/min/max/mode) column gets a trait entry.
- **Size of the sampled plants (height, DBH, basal diameter, crown size...) is a
  context, not a trait**, when it describes the measured individuals/populations
  ("how big is this plant") -- map it under `contexts:` as an `entity_context`
  (e.g. `context_property: DBH (population mean)`, `tree height (m)`), so the
  other traits' values carry it. Only map `plant_height`/`stem_diameter` etc. as
  traits when the value is a species or population *maximum* ("how big can this
  plant get"). Otherwise users would pool sizes from plants of every age as if
  they were a species trait.
  **Whole-plant leaf area, whole-plant biomass and relative growth rates** (RGR
  of height, diameter, leaf area or mass) are allometric for the same reason:
  they reflect plant age and size, not anything comparable across species,
  sites or treatments. They are never traits. Don't propose adding them to
  traits.yml or raise them as a question; just add one line to `notes:`:
  "Whole-plant leaf area, biomass and relative growth rate data exist in the
  data.csv file." Don't say they aren't mapped (Pan_2026).
- `basis_of_value:` -- `expert_score` for observational/scored categorical
  traits (the norm for the three pollination traits above across this repo);
  `measurement` for a directly measured quantitative trait; check existing
  usage for the same trait before deviating.
- `replicates:` -- set this **per trait entry**, not as a dataset-level
  column mapping, unless the dataset genuinely has one comprehensive,
  populated column of real per-row sample sizes backing every trait (rare
  for a small manually-extracted single-paper dataset). Every categorical
  trait (`value_type: mode`) gets `replicates: .na`, even when the raw data
  does carry a real per-row count (e.g. how many individuals were examined
  for one `flower_visitor` sighting) -- that number belongs in an
  `entity_context`, not in `replicates`, which is for how many samples
  underlie one reported numeric *value*, not how many individuals were
  involved in an observation.
  **The correct value follows directly from `entity_type:` above, per the
  real schema text (`schema$austraits$elements$traits$elements$replicates`):**
  `entity_type: species` (a taxonomic-description/invariant-categorical fact)
  gets `replicates: .na`. `entity_type: individual` gets `replicates: 1` (one
  organism, one measurement) -- not a stated sample size, since there's only
  ever one -- **always, unless the methods explicitly state otherwise.** A
  per-specimen mean over many cells (e.g. Johnson_1980's stomatal size per
  herbarium voucher) is still `1`, not `.na` or `unknown`. **But keep
  `value_type` and `replicates` consistent:** when each individual's value is
  the mean of a stated number of measurements (Ottaviani_2015: bark thickness
  averaged from five readings per stem), use `value_type: mean` with
  `replicates: 5`. Never pair `value_type: mean` with `replicates: 1`. `entity_type: population` must **never** be `.na` -- it's a
  number (`replicates: 20`), a range (`replicates: 2-3`), a column reference
  when a real per-row count backs every value (`replicates: n_column`), or
  the literal string `replicates: unknown` when the source genuinely doesn't
  state a count. Calling something `species` specifically to justify a lazy
  `.na` is the same mistake as above, just approached from the `replicates:`
  side instead of the `entity_type:` side.
  **When one numeric trait mixes entity types across rows** (a long-format
  dataset with per-specimen and multi-specimen summary rows), build a
  `replicates` column in `custom_R_code` and point the numeric traits at it:
  `replicates = dplyr::case_when(entity_type == "individual" ~ "1",
  entity_type == "population" ~ as.character(n), TRUE ~ NA_character_)`.
  Coerce with `as.character()`, because the build reads numeric-looking
  columns as doubles and `case_when` won't mix types. Categorical traits keep
  `replicates: .na` in their own entries. (Johnson_1980.)
  **Several samples per individual (branches, leaves or cores from the same
  tree) are averaged to one individual mean, never kept as separate values
  of the same individual** behind a "branch replicate" context or an
  observation number. Keep the per-sample rows in `data.csv`, then in
  `custom_R_code` apply any exclusions per sample, `group_by()` the
  individual (plus its location, taxon, date and per-individual contexts such
  as DBH), and `summarise()` each trait to its mean plus a `<trait>_n` count
  of samples with a value. Map each trait with `value_type: mean` and
  `replicates: <trait>_n`. Coerce to numeric before averaging
  (`as.numeric()`), and return `NA_real_` when every sample is missing. When a
  trait is the inverse of a source ratio (Huber value from leaf area per
  sapwood area), invert each sample before averaging, because the mean of the
  ratios is not the inverse of their mean (Anderegg_2020).
  **Never write an unquoted `replicates: n` (or any bare single-letter/
  `yes`/`no`-like value) as a column-reference** -- R's `yaml` package
  (what `read_metadata()` uses) parses bare `n`/`no`/`y`/`yes` (any case) as
  a *boolean*, so `replicates: n` silently becomes `replicates: FALSE` for
  every row, not a lookup of a column named `n`. This passes `dataset_test()`
  and the build without error; it just produces wrong data. Quoting it
  (`replicates: 'n'`) works, but the sturdier fix is to **rename the raw
  data.csv column itself** away from the bare `n`/`y`/`yes`/`no` (e.g. `n` ->
  `replicates`) so the reference (`replicates: replicates`) is never a
  landmine in the first place -- quoting only works if you remember to do it
  at every single reference to that column, everywhere in the file.
- `methods:` -- one paragraph *per trait*, describing what evidence
  distinguishes this trait's records from a sibling trait's (e.g. what
  separates a `pollination_vector_known` record from a
  `pollination_vector_possible` or `flower_visitor` record for the same raw
  dataset). Same verbatim-from-the-manuscript rule as `sampling_strategy:` in
  Step 3 applies here when the distinction is actually described in a
  reference's Methods text -- quote it rather than paraphrasing, and name
  which reference (primary or secondary_NN) it came from if it isn't the
  primary one. Only fall back to your own words, grounded in whatever
  method/evidence columns the raw data actually carries (e.g. a `METHOD` and
  `POLLINATION EVIDENCE` column pair -- group the distinct (method, evidence)
  combinations per trait first, `groupby`-style, same idea as Step 1 of
  `convert-raw-data-file-into-data-csv`), when no reference you can access
  actually describes the distinction in its own words -- and say so plainly
  (chat report + a `questions:` entry) rather than presenting the paraphrase
  as sourced.
  **When the Methods never say how a trait was scored** (e.g. fire responses
  that appear only in an appendix's species accounts), quote the closest
  verbatim text (the appendix caption, plus the relevant Methods sentences,
  joined with ` ^p `). Follow it with one short, neutral line saying what the
  trait records. Don't use words like "inferred", "assumed" or "presumably",
  which cast doubt on the authors' method. Put any doubt in `questions:`
  instead. (Saunders_2024.)
- **Choosing `flower_visitor` vs `pollination_vector_possible`:** when the
  contributors describe their data as flower-visitor interactions (all
  animal visitors recorded), every record is `flower_visitor`, even if
  visitors were only recorded when they contacted anthers/stigma. Use
  `pollination_vector_possible` only when the source itself frames visitors
  as possible/assumed pollinators (pollen loads, pollen collection,
  "potential pollinators"). Don't follow a same-lab precedent over the
  contributors' own wording, and don't split one survey across the two
  traits by visitor group (DrewSmythe_2023).
- **A protocol that differs from precedent is not a reason to leave a value
  unmapped.** Standing-crop nectar in open flowers is still
  `flower_nectar_volume`, although earlier datasets bagged flowers to measure
  production; say "standing crop in unbagged flowers" in `methods:`. Ask only
  when the concept itself doesn't fit the trait (Popic_2016: "That doesn't
  mean you shouldn't map them!").
- **Reproductive output from manipulations is not a trait (Scaccabarozzi_2018,
  2020, 2025).** Map fruit set, fruit initiation, seed set, seeds per fruit
  and seed mass per fruit only for unmanipulated, open-pollinated plants. Keep
  rows from bagging, hand self- or cross-pollination, supplementation,
  emasculation or anther manipulation in data.csv, and drop them in
  `custom_R_code` (e.g. `dplyr::filter(!(trait == "fruit_set_proportion" &
  dplyr::coalesce(pollination_treatment, "") != ""))`). Use them only to
  score `breeding_system`, quoting the results in its `methods:`. Seed set
  in flowers bagged against all visitors is `autogamy`, in the same
  `breeding_system` value as the authors' conclusion (`autogamy
  self-compatible`). Never record it as `pollination_vector_*: autonomous`,
  because a vector trait with no pollinator would mislead a meta-analysis
  (Popic_2016). A `pollination treatment` context
  is then usually unused and can be dropped. Older datasets (Lopresti_2023,
  Lopresti_2023_2, Freestone_2026, Ladd_2023, Reiter_2025, EakinBusher_2016)
  still map treatment outcomes; change them only when the user asks.

**Trait-value matching against `allowed_values_levels` is case-insensitive
at build time** (`traits.build`'s actual value-matching, not just the
substitutions-file curation check in `update-substitutions-file`) -- don't
add a `substitutions:` entry just to fix letter-casing (e.g. raw `C3`/`C4`
mapping to allowed values `c3`/`c4` needs no substitution at all; the raw
value already matches as-is). Only add a substitution for a genuine
spelling, synonym, or compound-value difference -- check whether the raw
value already matches case-insensitively before writing one.

**Never add a new synonym to a shared `config/traits.yml` value as a
shortcut for resolving one dataset's raw spelling -- that belongs in a
per-dataset substitution, almost always.** **Never write a new trait,
allowed value or `published_classes.csv` row unless the user explicitly asks
for it.** "We need to work out a trait for this" means propose a definition
in chat and wait. Until then, the data stay in data.csv under a candidate
name, with a line in `notes:` (Lamont_2026: "When did I add
flower_anthesis_diel_timing as a trait??"). The same applies when drafting a
*new* trait the user has asked for: write its definition and allowed values for broad use across
datasets, and give a value `(Synonyms, ...)` only for genuine, widely used
equivalent terms -- never one study's own category wording (the Warwick_2017
wood anatomy traits had all such synonyms stripped). When tagging terms in a new
trait's first (coded) description half, reuse codes already in
`~/GitHub/APD/data/published_classes.csv` first; only then search the ontology files
in `~/OneDrive - UNSW/Documents/data_for_GitHub_repos/APD/ontologies`
(po.obo, pato.owl, to.obo, go.obo, chebi.obo, envo.owl, NCIT.owl, ...) -- check synonyms
too ("cell membrane" is an exact synonym of GO:0005886 plasma membrane). Add each newly
tagged code as a row in published_classes.csv (same columns, identifier order, CRLF) and
tell the user exactly which rows you added -- keep new terms few (Griffith_2015).
A categorical trait's name never ends in a numeric-sounding word (length,
thickness, width, diameter, density, count, frequency, ...) -- add `_categorical`
(`wood_fibre_wall_thickness_categorical`) and keep the plain name for the numeric trait.
Keywords are checked against published_classes.csv; `trait_group` terms against
`APD_trait_hierarchy.csv`. A real mistake made and corrected
in this repo's history: several raw family/genus names from one dataset's
animal-visitor table (`Apidae`, `Muridae`, `Pteropodidae`, `Amegilla`,
`Braunsapis`/`Exoneura`) got added as new `(Synonyms, ...)` entries on
`bee`/`rodent`/`bat`/`anthophorini`/`allodapini` directly in `config/traits.yml`,
reasoning "this taxon genuinely belongs to that broader group" -- but that
reasoning proves too much: nearly *any* family is a child of *some* allowed
value's broader clade, and admitting every one would make the shared
vocabulary balloon with taxon names that are really just one dataset's
substitution. The correct test for a **new** global synonym is much
narrower than "is this taxonomically true" -- only add one when:
- it's a genuine **exact synonym**, the Latin name *for the same concept*
  the English value already names (`marsupial` / `Marsupialia`,
  `rodent` / `Rodentia` -- not `Muridae`, which is one family *within*
  Rodentia, a different, narrower concept even though every member is
  technically a rodent), or
- the value's own `config/traits.yml` description **already explicitly
  names that family/genus** (`carpenter_bee`'s description already says
  "genus *Xylocopa*", `stingless_bee`'s already says "genera *Tetragonula*
  and *Austroplebeia*" -- so listing those as synonyms documents what the
  definition already commits to, it doesn't extend it).

Anything else -- a raw value that's merely *a kind of* the broader group,
however confidently identified -- is a per-dataset substitution (this
dataset's `substitutions:` block or `substitutions.csv`), never a
`config/traits.yml` edit. This matters more for the pollination-interaction
traits (`pollination_vector_known`/`_possible`, `flower_visitor`) than most:
their definitions are still under active development ahead of being
contributed to APD, where AusTraits' trait vocabulary is formally
versioned and cited -- once merged there, a value's allowed synonyms are
far harder to change, so an addition that seemed harmless as a shortcut
today is a much bigger deal once it's upstream. When genuinely unsure
whether something clears the bar above, default to the substitution and
flag the judgment call to the curator rather than editing the shared file.

**Replicate observations at the same (taxon, location) sharing no other
distinguishing column** (a real, user-confirmed pattern -- e.g. several rows
recording different flower visitors seen at the same site for the same
species) need a counter before they can pivot or before duplicate rows would
otherwise look like meaningless repeats. **Never add `generate_observation_numbers`
proactively -- only when the user explicitly asks for it and names the
grouping columns.** This is not a minor style preference: reaching for it as
a default, pre-emptive step is a *known, repeated mistake* that papers over
other, more serious errors instead of surfacing them. Two concrete ways it
does this:
- **It masks a missing or wrong `location_name` mapping.** What looks like
  "the same taxon recorded twice at the same site" is often actually two
  *different* sites that got collapsed to one because the location column
  wasn't identified/cleaned correctly. Silently adding an observation counter
  makes the rows pivot cleanly, but hides the real bug -- the fix is to find
  and fix the location mapping, not to launder the duplication away.
- **It masks an `entity_type` that should be `individual`, not
  `population`.** If every row genuinely is a distinct individual-level
  observation (e.g. one visitor-insect sighting, one tagged plant), the
  "repeats" aren't repeats at all -- they're real data at a finer grain than
  `population`. Adding an observation counter to force a population-level
  pivot is choosing the wrong entity model instead of reconsidering it.
A repeat can just as easily mean "the same value was read in twice" as "a
genuine second observation, correctly modelled at population level" -- and
that distinction is a judgement call for the curator, not a default to
assume. So: when you notice rows that look like duplicates, stop and flag it
to the user (mention the possible causes above) instead of reaching for this
helper on your own initiative. When the user does ask for it, confirm the
grouping columns with them, then use the repo's own helper rather than
hand-rolling it:
```r
custom_R_code: '
  data |>
    generate_observation_numbers(<grouping column(s), e.g. species, location_name>)
'
```
(`generate_observation_numbers()`, defined in `R/custom_R_code.R`, adds a
`observation_number` column via `dplyr::row_number()` within the grouping
columns given). Wire the resulting column in as its own context, matching
the pattern used across `Ritchie_2021`/`Gosper_1999`/`Davis_2026`/
`Cornwell_2018`:
```yaml
contexts:
- context_property: replicate observations
  category: temporal_context
  var_in: observation_number
```

**A raw source that records the same categorical identity across several
parallel columns of differing taxonomic/conceptual precision** (e.g. an
animal-visitor table with a species binomial, genus, family, order and class
all as separate columns, only some of which will resolve to a trait's
controlled vocabulary) needs two things, not just a single best-guess
`var_in:` column:
1. **Two derived columns, created via `custom_R_code` -- never by hand-editing
   `data.csv`** (`data.csv` should stay a byte-identical, traceable copy of
   the raw/source file; see the `custom_R_code` gotchas above) documenting,
   per row, which of the source columns supplied the most specific value that
   actually resolves to the trait's `allowed_values_levels` (by name, e.g.
   `Pollinator match column`) and what that raw value was (e.g. `Pollinator
   match value`) -- `trait_name:` maps in from the second column, and the
   first exists purely so a future curator can trace any mapped value
   straight back to which source field produced it, without re-deriving the
   matching logic. A `dplyr::case_when()` keyed on genus/family/order (most
   specific first, falling back to coarser ranks) inside `custom_R_code` is
   the way to build this -- remember `custom_R_code` reads `data.csv` via
   `read_csv_char()`, so every column is character type even for what look
   like 0/1 flag columns (compare `pol == "1"`, not `pol == 1`). Only fall
   back to a coarser column (family, then order, then class) when nothing at
   a more specific level resolves -- check each candidate value against the
   trait's actual `allowed_values_levels`/synonyms programmatically (see
   `config/traits.yml`'s `(Synonyms, ...)` parenthetical on each value) rather
   than assuming a column's typical rank order always wins; a real taxonomic
   fact (e.g. a genus belonging to a named tribe, or a family that's entirely
   one vocabulary term) may need a new synonym added to `config/traits.yml`
   rather than a per-dataset substitution -- see `update-substitutions-file`
   for that distinction. (An older dataset already in this repo may have
   these two columns baked into a checked-in `data.csv` instead -- that
   reflects an earlier convention, not the pattern to follow now.)
2. **A separate `<subject> taxon name` entity_context** (matching
   `flower visitor taxon name` in `Ritchie_2021`/`Gosper_1999`/`Davis_2026`)
   recording the single most specific name documented for that record
   *regardless* of whether it resolves to a controlled value -- so a species
   identified all the way down (e.g. a woodswallow species with no
   family-specific pollinator-vector vocabulary term, mapped to the coarser
   `bird`) still has its real identity preserved for anyone who wants it,
   rather than being silently flattened to whatever generic value the trait
   itself needed.

## Step 5 -- validate

A PostToolUse hook (`.claude/hooks/check_metadata_yml.py`) already re-checks
every `data/*/metadata.yml` edit for the bare-y/n/yes/no-becomes-boolean
gotcha and the `custom_R_code:`/`collection_date:` ordering gotcha
automatically, and leaves a reminder when every trait in the file is
`entity_type: species` alongside a real `locations:` block -- so those three
don't need a manual re-check here. The `location_id`-goes-NA consequence
itself still has no mechanical check (it needs a real build), so the steps
below remain the only way to catch it.

Parse the finished file with `yaml.safe_load` as a first pass, but don't
stop there -- `yaml.safe_load` will happily "succeed" on a file that's
actually broken from `traits.build`'s own perspective, because
`read_metadata()` extracts some fields (`custom_R_code:`, see above) by
scanning raw lines rather than through normal YAML parsing. When R and the
`traits.build` package are available, validate with the real function
instead/as well:
```r
m <- traits.build:::read_metadata("data/<id>/metadata.yml")
```
and confirm `m$source$primary$key`, `length(m$traits)`, `length(m$contexts)`
and `length(m$locations[[1]])` (if already filled) look right. If the
dataset has a `custom_R_code:`, also run it through
`traits.build:::process_custom_code()` against the real `data.csv` (after
`source("R/custom_R_code.R")` so helpers like `generate_observation_numbers`/
`replace_duplicates_with_NA` are in scope) to confirm it actually parses and
produces the expected columns -- this is the check that has caught every
real bug in this skill's own worked examples; `yaml.safe_load` alone missed
all of them.

If `locations:` is non-trivial (more than one named location, or any location
beyond a single site with no per-record variation), run the real
`dataset_build()` (not just `read_metadata()`) and check
`unique(result$traits$location_id)` explicitly. If it comes back all-`NA`
while `entity_type:` includes `species` anywhere, that's the `species`-nulls-
`location_id` gotcha from Step 4, not a genuine "no location data" situation
-- the build gives no error or warning either way, so this check is the only
way to catch it.

## Step 6 -- report back / flag uncertainty

Don't silently present a guess as a fact. Anything inferred rather than
sourced directly from what the user gave you -- an expanded author given
name, a taxonomically-uncertain `entity_type` choice, an assumed
`institution` for a thesis -- goes in the chat report *and* as a
`questions:` entry (`question1:`, `question2:`, ... -- grep existing
`questions:` blocks for the exact style) in the file itself, so a future
curator reviewing the dataset sees it even without reading the chat log.

**Questions go to the authors, so write them for the authors.** Each entry is
one plain question about their data, in their words: quote the sentence or
table cell, then ask something they can answer directly (`Does "dehisced"
here mean the flowers dropped off?`). Don't name AusTraits traits, mappings
or candidate traits, and don't walk them through our reasoning. Authors get
confused by circuitous questions, or by being asked to fit their data onto
our trait definitions. Decisions that are ours to make (which trait a value
maps to, `basis_of_record`, candidate traits) go in `notes:`, not
`questions:` (Lopresti_2023_2).

**Only ask what an author could still answer.** Nobody remembers years later
whether one bee sat on foliage or flowers, or which of two dates in their own
tables is right. Resolve these yourself and don't record them in `notes:`
either: follow what the source says, take the primary table when two tables
disagree (Table S1 over Table S3), and treat an explicit identification field
(Plant ID) as correct over a free-text note that contradicts it, which is often
copied from the row above (Dorey_2021).
