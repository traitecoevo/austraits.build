---
title: "AusTraits–NVIS growth form crosswalk: decisions and scoring rules"
author: "Elizabeth Wenk"
date: "8 December 2026"
---

This is the record of the decisions behind the crosswalk that converts AusTraits growth form records into NVIS growth forms: what is scored, which evidence counts, the order the rules are applied in, and how each rule was settled. It replaces earlier notes and will be updated when AVH growth form records are available (section 7).

## 1. Scope and principles

- **What is scored.** Every taxon accepted in the Australian Plant Census (APC, 14 January 2026) at the rank of species, subspecies, variety or form, including naturalised taxa. Names identified only to genus or family are not scored; they need growth forms from NVIS directly. Bryophytes, lichens and lower plants are not scored (there are no AusTraits growth form data for them).
- **Definitions.** NVIS growth forms as defined in the NVIS Yellow Book, version 4.
- **Comparison.** NVIS_TERRAv0, the NVIS team's current growth forms. NVIS names that are synonyms or variant spellings are matched on their current APC name.
- **The NVIS definitions take precedence over the NVIS_TERRAv0 scoring.** Where NVIS_TERRAv0 departs from a definition (for example a Restionaceae scored rush), the crosswalk follows the definition and the NVIS_TERRAv0 score is to be corrected. There are two deliberate exceptions, where the rule was set to match the NVIS_TERRAv0 scoring because the definition gives no usable boundary: the shrub or tree height cut-off (section 4.12), and "tree or mallee" and mallets (section 4.11). Mallees themselves follow the definition's 8 m height, which NVIS_TERRAv0 does not.
- **Two growth forms.** Each taxon gets a first growth form and, where its records support another, a second (section 4.14).
- **Agreed by.** The rules in sections 3 and 4 follow the revisions agreed by Donna Lewis, Sarah Maunsell and Lizzy Wenk on 1 December 2026, and the decisions recorded with each rule since then.

## 2. Evidence: sources and how they are weighed

**Sources.** The crosswalk uses the 2026 re-extractions of the national and state floras: Flora of Australia online (the ABRS_2026 datasets), PlantNET (NHNSW_2026), VicFlora (RBGV_2026), Flora of South Australia (SAH_2026), FloraNT (NT_2026), FloraBase (WAH_2026_1 to WAH_2026_4) and Queensland WildNet (WildNet_2026). It also uses EUCLID (CPBR_2026), WATTLE (WATTLE_2026), Grasses of Australia (AusGrass3_2026), Australian Tropical Rainforest Plants (ATRP_2026), several books and revisions (Cooper_2004_2, Chinnock_2007_2, Brophy_2013, George_2002, Thompson_1989, Bean_1992), the WA orchid and tropical fern fact sheets (Newmann_2026, LucidFerns_2026), and a few older compilations (McGlone_2015, Maslin_2012, SPRAT_2025, GrassBase_2014, Cooper_2004, Cooper_2013, Metcalfe_2020_2).

**Gap-filling.** Wenk_2026 re-scores, from the original descriptions, the taxa the flora extractions miss, with all growth forms in text order. The earlier compilations Wenk_2022, Wenk_2023 and Wenk_2025 supply a plant growth form only for taxa no other dataset gives one. Their substrate, stem growth habit and branching records always count.

**Counting.** For each taxon the crosswalk counts the number of datasets reporting each growth form value, not the number of records, so the most commonly reported form wins.

**Qualifiers.**

- Values a flora qualifies as rare or occasional ("tree, or rarely a shrub") are dropped before counting. The terms are: rarely, very rarely, more rarely, occasionally, sometimes, at least sometimes, less commonly, less often, sporadically, infrequently and seldom.
- Values qualified as usual (usually, mostly, often, normally, commonly, generally, mainly, predominantly) are flagged, and decide the order of a tree and shrub tie in the authoritative sources ("spreading shrub or mostly erect tree" is tree, then shrub; both are kept).

**Authoritative sources.**

- **EUCLID and WATTLE** are taken as correct for every taxon they treat. For those taxa and traits, the records of all other datasets are dropped.
- **Flora of Australia** takes precedence in the same way for the growth form of any taxon whose records give two or more woody forms (tree, mallee, shrub).

These sources are referred to below as EUCLID, WATTLE or FoA.

**Text order.** The 2026 extractions and the newer books keep multiple values in the order the text gives them ("shrub or tree" vs "tree or shrub"). Older datasets sort values alphabetically, so their order is not used.

**Height.** The height used is the median height of Australasian Virtual Herbarium specimens (AVH_2026; where a specimen gives a range, the larger value). Where there are no AVH heights, the mean height across AusTraits is used.

**Leaf size** (heath rule only):

- A measured leaf area where there is one; otherwise leaf length × width × π/4, assuming an elliptical leaf.
- The smaller of leaf and leaflet is used.
- Each dataset's minimum and maximum are averaged, then the datasets.
- Mokany_2015's leaf areas are excluded. They were calculated from length and width (not measured) and contain errors, such as 1,002 mm² for small-leaved epacrids with leaves of 15–20 mm².
- Leaf sizes for 29 Western Australian epacrids missing from all floras were transcribed from Bentham's *Flora Australiensis* vol. 4 (1869) into Wenk_2025.

## 3. Scoring sequence

Rules are applied in this order. A taxon takes the first growth form whose rule it meets. "Records" means the dataset counts in section 2.

| Order | NVIS growth form | Rule |
| ---: | --- | --- |
| 1 | seagrass | Posidoniaceae, Zosteraceae, Cymodoceaceae; *Halophila*, *Thalassia*, *Enhalus* |
| 2 | sedge | Cyperaceae, Restionaceae, Anarthriaceae, Ecdeiocoleaceae, with no exceptions |
| 3 | heath shrub | All Ericaceae, whatever their height or leaf size, including epiphytic and climbing epacrids (4.9) |
| 4 | epiphyte | Mistletoes (Loranthaceae; *Viscum*, *Notothixos*, *Korthalsella*); otherwise more epiphyte records than terrestrial plus semiaquatic, unless tree is the most common woody form |
| 5 | tree-fern | Fern family with a palmoid record |
| 6 | fern | Fern families (Polypodiidae and the lycophyte, Marattiaceae, Ophioglossaceae, Equisetaceae and Psilotaceae families) |
| 7 | cycad | Cycadaceae, Zamiaceae |
| 8 | grass-tree | *Xanthorrhoea* |
| 9 | palm | Arecaceae, *Pandanus*, or palmoid records at least as common as each woody form |
| 10 | rush | The rush genus and family list (section 4.5), unless the records make the taxon a vine or woody (*Lomandra* excepted) |
| 11 | forb | Centrolepidaceae |
| 12 | hummock grass | *Triodia*, *Plectrachne* |
| 13 | tussock grass | Poaceae that are annual, or have a tussock, tufted or caespitose record |
| 14 | other grass (spreading) | Other Poaceae with rhizome or stolon records; `other_grasses_spreading` in the output |
| 15 | other grass | Other Poaceae: not annual, with no tussock, rhizome or stolon records; `other grass` in the output |
| 16 | vine | Climber records at least as common as both woody and herb records |
| 17 | samphire shrub | *Batis*, *Suaeda*, *Tecticornia*, herbaceous species included |
| 18 | chenopod shrub | The 23 chenopod genera, herbaceous species included; *Nitraria*, *Frankenia*, *Lawrencia* and *Trianthema* with at least as many woody as herb records |
| 19 | forb | More herb records (herb, geophyte, subshrub) than woody records |
| 20 | heath shrub | Shrubs of Myrtaceae, Fabaceae and Proteaceae 2 m or less with leaves under 225 mm²; both measurements needed |
| 21 | tree mallee, mallee shrub, tree or shrub | The most common woody form, with ties settled as in sections 4.11 and 4.12 |
| 22 | forb | Herb records only |
| 23 | aquatic | Aquatic, floating or submerged records and no other growth form |

Second forms are added after this sequence (section 4.14).

## 4. The rules and how they were settled

### 4.1 Seagrass

Seagrass families and genera are scored first, so that their aquatic records never make them "aquatic".

### 4.2 Sedges

- **Rule.** Cyperaceae and Restionaceae, as named in the NVIS definition, plus Anarthriaceae and Ecdeiocoleaceae. The last two are small restio-like families that older treatments placed in Restionaceae.
- **No exceptions** (agreed 1 December 2026). Tussock-forming Cyperaceae stay sedges and are not tussock grass, even where NVIS_TERRAv0 scores them as tussock grass.
- **Order.** The sedge rule runs before the epiphyte and growth form rules. Sedges can still be aquatic, as their second form (4.13).

### 4.3 Epiphytes

- **Rule.** Mistletoes by family and genus; otherwise taxa recorded more often as epiphytes than as terrestrial or semiaquatic.
- **Hemiepiphytes.** Strangler figs are not epiphytes: a taxon whose most common woody form is tree is scored tree.

### 4.4 Ferns, cycads, grass-trees and palms

- These are scored by family or genus, as in the NVIS definitions.
- A fern with a palmoid record is a tree-fern.
- Large basal rosettes (*Doryanthes*, *Agave*, *Aloe*, *Yucca*) count as shrub records, unless their palmoid records make them palms.

### 4.5 Rushes

**The definition.** NVIS defines rushes as herbaceous, usually perennial erect monocots that are neither grasses nor sedges, and names Juncaceae, Typhaceae, Liliaceae, Iridaceae, Xyridaceae and the genus *Lomandra*. Liliaceae is meant in its old, broad sense. Most of that family is now in other families, and APC Liliaceae holds only *Lilium*.

**Rule (7 and 8 December 2026).** Rushes are applied as a list of genera that accounts for these family splits. Family names on the list cover the whole family. A taxon is a rush when its genus or its family is on the list, unless its own records make it a vine or a woody plant (below).

| Current APC family | Genera on the list |
| --- | --- |
| Alstroemeriaceae | *Alstroemeria* (and the family) |
| Amaryllidaceae | *Amaryllis*, *Calostemma*, *Crinum*, *Habranthus*, *Hippeastrum*, *Hymenocallis*, *Leucojum*, *Narcissus*, *Nerine*, *Pancratium*, *Proiphys*, *Sternbergia*, *Zephyranthes* (and the family) |
| Asparagaceae | *Acanthocarpus*, *Agave*, *Albuca*, *Arthropodium*, *Asparagus*, *Aspidistra*, *Chamaescilla*, *Chamaexeros*, *Chlorophytum*, *Cordyline*, *Dichopogon*, *Dracaena*, *Eustrephus*, *Furcraea*, *Hyacinthoides*, *Lachenalia*, *Laxmannia*, *Ledebouria*, *Lomandra*, *Muscari*, *Ornithogalum*, *Polygonatum*, *Romnalda*, *Scilla*, *Sowerbaea*, *Thysanotus*, *Xerolirion*, *Yucca* (and the family) |
| Asphodelaceae | *Aloe*, *Aloiampelos*, *Asphodelus*, *Bulbine*, *Kniphofia*, *Trachyandra* (and the family) |
| Colchicaceae | *Baeometra*, *Burchardia*, *Colchicum*, *Gloriosa*, *Iphigenia*, *Kuntheria*, *Schelhammera*, *Tripladenia*, *Wurmbea* (and the family) |
| Dasypogonaceae | *Baxteria*, *Calectasia*, *Dasypogon*, *Kingia* (and the family) |
| Iridaceae | The family, including *Patersonia*, *Diplarrena*, *Orthrosanthus*, *Libertia* and the naturalised genera |
| Juncaceae | The family (*Juncus*, *Luzula*) |
| Liliaceae | The family (*Lilium*) |
| Typhaceae | The family (*Typha*) |
| Xyridaceae | The family (*Xyris*) |
| Other former Liliaceae (8 December 2026) | Alliaceae, Blandfordiaceae, Boryaceae, Doryanthaceae, Hemerocallidaceae (*Dianella*, *Caesia*, *Tricoryne*), Hypoxidaceae (*Hypoxis*, *Pauridia*), Luzuriagaceae, Philydraceae, Ripogonaceae, Smilacaceae and Tecophilaeaceae (whole families) |

**Other points about rushes.**

- **Vines and woody plants keep their form** (Donna Lewis, 8 December 2026). The definition describes rushes as herbaceous, so a listed taxon whose records make it a vine (the vine rule, 4.7) or woody (more woody than herb records) keeps that form: *Smilax* and *Ripogonum* are vines, most *Cordyline* and *Dracaena* are shrubs or trees, and *Doryanthes* is a shrub. Taxa recorded as forbs become rushes. *Lomandra* is excepted and is always a rush, because the definition names it.
- **Graminoid records are not used** to pick out rushes. AusTraits uses "graminoid" in a much narrower sense than the broad-sense Liliaceae of the NVIS definition.
- **Centrolepidaceae are forbs** (Donna Lewis, 8 December 2026), as in the NT Ecological Attributes dataset. Until then they were rushes from the earlier crosswalk rules.
- **Earlier rules come first.** The palm and grass-tree rules run before the rush rule, so the few listed taxa with palm-like records (some *Agave*, *Yucca*, *Aloe*, *Dasypogon*, *Kingia*) are palms, and *Xanthorrhoea* is always grass-tree.
- **Mismatches with NVIS_TERRAv0.** All six rush mismatches are agreed NVIS_TERRAv0 errors, to be corrected to the crosswalk's growth form: *Baloskion australe*, *B. pallens* and *B. stenocoleum* (Restionaceae, so sedge), *Juncus kraussii* (rush) and *Lomandra effusa* and *L. multiflora* subsp. *dura* (rush).

### 4.6 Grasses

All Poaceae are grasses. Within Poaceae:

- **Hummock grass.** *Triodia* and *Plectrachne* (spinifex) only.
- **Tussock grass.**
  - All annual grasses (agreed 1 December 2026), because annual grasses are tufted, not rhizomatous or stoloniferous.
  - Any grass with a tussock, tufted or caespitose record. A tussock record wins over a spreading record.
- **Other grass, spreading.** Grasses with rhizome or stolon records and no tussock record (agreed 1 December 2026). The records can be in stem growth habit (stoloniferous, rhizomatous, creeping, mat-forming), storage organ (rhizome) or clonal spread mechanism (rhizomes, stolons). The output calls this `other_grasses_spreading`, and it is matched to NVIS "other grass".
- **Other grass, without evidence** (7 December 2026). Grasses that are not hummock grasses, not annual, and have no tussock, rhizome or stolon records (mostly recorded only as "graminoid") are NVIS "other grass". The output calls them `other grass`, kept apart from `other_grasses_spreading` so they can be checked against AVH growth forms (section 7). Until 7 December these were tussock grass by default. At this version they are 59 native taxa, mainly *Micraira* (6), *Austrostipa* (5), *Digitaria* (5), *Eriachne* (5) and *Panicum* (4). *Austrostipa* are normally tussock grasses, so these are good cases to check.

### 4.7 Vines

A taxon is a vine when climber records are at least as common as both its woody and its herb records. Sprawling or scrambling plants are not vines.

### 4.8 Chenopod and samphire shrubs

- **Samphire shrubs.** *Batis*, *Suaeda* and *Tecticornia* (agreed 1 December 2026).
- **Chenopod shrubs.** Listed by genus, not by family, because Chenopodiaceae will expand taxonomically to include taxa that should not be in this group (agreed 1 December 2026). The 23 genera are *Atriplex*, *Bassia*, *Beta*, *Chenopodium*, *Didymanthus*, *Dissocarpus*, *Dysphania*, *Einadia*, *Enchylaena*, *Eremophea*, *Eriochiton*, *Maireana*, *Malacocera*, *Monolepis*, *Neobassia*, *Osteocarpum*, *Rhagodia*, *Roycea*, *Salicornia*, *Salsola*, *Scleroblitum*, *Sclerolaena* and *Threlkeldia*.
- **Herbaceous species included.** Herbaceous species of the samphire and chenopod genera are still samphire or chenopod shrubs (agreed 1 December 2026).
- **Other NVIS chenopod genera.** *Nitraria*, *Frankenia*, *Lawrencia* and *Trianthema* are on the NVIS chenopod list but are not Chenopodiaceae. They are chenopod shrubs only when their woody records are at least as common as their herb records.
- ***Wilsonia*** is a normal shrub, not a chenopod shrub (agreed 1 December 2026).

### 4.9 Heath shrubs

**Rule.** The genus lists, heath-habitat requirement and leaf-length rules used before December 2026 have been dropped (agreed 1 December 2026). Instead:

1. **Families.** Ericaceae, Myrtaceae, Fabaceae and Proteaceae (agreed 1 December 2026). All Ericaceae are heath shrubs, whatever their height or leaf size (Donna Lewis, 8 December 2026); the limits below apply to the other three families.
2. **Height 2 m or less.** Median AVH height, else mean height. Set on 1 December 2026 as "under 2 m" and changed on 7 December 2026 to "2 m or less". Whether 4 m, as for shrub or tree (4.12), would suit better is still to be tested (section 6).
3. **Leaves under 225 mm².** Measured area, else length × width × π/4; the smaller of leaf and leaflet; minimum and maximum averaged (agreed 1 December 2026).
4. **Ericaceae have no limits** (8 December 2026). On 1 December all Ericaceae were to be heath. On 7 December the 2 m and 225 mm² limits were applied to Ericaceae as a temporary suggestion, which made 33 native Ericaceae (mostly large-leaved *Dracophyllum*, *Trochocarpa*, *Gaultheria* and *Rhododendron*) shrubs or trees. Donna Lewis confirmed the strict rule on 8 December. The Ericaceae rule runs before the epiphyte and vine rules, so the climbing and epiphytic epacrids *Prionotes cerinthoides* and *Paphia meiniana* are heath shrubs, with vine as their second form (8 December 2026).
5. **Missing data** (8 December 2026). Myrtaceae, Fabaceae and Proteaceae need both a height and a leaf area; without them they are shrubs, not heath shrubs ("let's be conservative, until the data does exist", Donna Lewis). A leaf length without a width gives no leaf area, so it is not enough.
6. **Second form.** Every heath shrub is also scored shrub as its second form (agreed 1 December 2026), except Ericaceae with climber records, which get vine (8 December 2026).

**Mismatches.** NVIS_TERRAv0 uses heath shrub for very few taxa, so most crosswalk heath shrubs are shrubs in NVIS_TERRAv0. These are differences in the NVIS_TERRAv0 scoring, not crosswalk errors, and all of them match through the second form. Heath shrub and shrub share a height class.

### 4.10 Forbs and low woody plants

- **Subshrubs are forbs, not shrubs** (agreed 1 December 2026). Subshrub records are counted with herb and geophyte records.
- **Forb rule.** A taxon is a forb when herb records outnumber woody records, so a single herb record does not override shrub records.
- **Exceptions.** The chenopod, samphire and Ericaceae heath rules run before the forb rule, so herbaceous chenopods stay chenopod shrubs, and Ericaceae subshrubs can be heath shrubs.

### 4.11 Mallees and mallets

**Mallees** (8 December 2026). When mallee is the most common woody form, the taxon is a mallee shrub when its mean height is under 8 m, and a tree mallee otherwise or when no height is known. The NVIS definitions separate the two by trunk number and diameter, and by height (mallee shrub "commonly less than 8 m tall", tree mallee "usually 8 m or more tall"). Floras describe a mallee simply as "a mallee", without trunk counts or diameters, so height is the only part of the definition the crosswalk can apply.

**How this was reached.** The 8 m rule was used in the crosswalk until 1 December 2026, when it was replaced by a rule taking tree mallee or mallee shrub from the taxon's tree and shrub records. That change was unintentional, and on 8 December, after a day in which all mallees were briefly tree mallee to match NVIS_TERRAv0, the 8 m rule was reinstated (LW). NVIS_TERRAv0 does not follow the 8 m height: of the 42 mallee-only taxa it scores tree mallee, 33 have a mean flora height of 8 m or less, and it scores only 7 taxa mallee shrub. Under the 8 m rule 5 of those 7 match, and 35 NVIS_TERRAv0 tree mallees are mallee shrubs in the crosswalk. As with heath shrubs, these are taken as differences in the NVIS_TERRAv0 scoring.

**"Tree or mallee"** (set to match NVIS_TERRAv0, 8 December 2026). A tree and mallee tie is tree, with the mallee form second, when tree is listed first more often; but when the median AVH height is 4 m or less the mallee form is first and tree second. Of 35 "tree or mallee" taxa, NVIS_TERRAv0 scores 24 as tree and 11 as tree mallee; all 3 with a median AVH height of 4 m or less are mallees, while a 5 m cut-off gains 5 mallees but loses 6 trees.

**Mallets** (set to match NVIS_TERRAv0; settled 8 December 2026). EUCLID describes 57 eucalypts as mallets (single-stemmed, without a lignotuber), and records them as mallee. NVIS_TERRAv0 scores most mallets as tree, but the smallest (*Eucalyptus eremophila*, to 5 m; *E. nutans*, to 3 m) as tree mallee. The crosswalk therefore counts a EUCLID mallet taller than 5 m as tree and one up to 5 m as mallee; under the 8 m mallee rule these small mallets are mallee shrubs. Mallets in other floras are not changed.

### 4.12 Tree or shrub

Many taxa are described with both forms ("shrub or tree"). Both forms are kept as first and second forms; these rules decide the order. When tree and shrub are equally common:

1. **Usual form first.** For EUCLID, WATTLE or FoA taxa, a form qualified as usual goes first ("spreading shrub or mostly erect tree" is tree, shrub; agreed 1 December 2026).
2. **"Tree or shrub" wording.** Where a record lists tree before shrub, tree goes first, even with equal counts (agreed 1 December 2026). Most records read "shrub or tree", so shrub listed first carries no information and is not used.
3. **Height cut-off for "shrub or tree".** For EUCLID, WATTLE or FoA taxa, tree goes first when the median AVH height is over 4 m; otherwise shrub goes first. This is the height of all specimens, whatever their form (agreed with the NVIS team, 7 December 2026).
4. **Other taxa.**
   - Multi-stemmed is shrub.
   - Single-stemmed and over 2 m is tree.
   - Over 6 m is tree.
   - Otherwise the form the text-ordered floras list first more often; failing that, shrub.

**How the 4 m cut-off was reached.** The 1 December rule used 2 m, from the NVIS tree definition (single-stemmed and over 2 m). Cut-offs from 2 to 8 m were then tested against the 136 NVIS_TERRAv0 taxa this rule decides. Matches peak at 4 m and fall away on either side:

| Rule | First-form matches with NVIS_TERRAv0 (of 136) |
| --- | ---: |
| 2 m cut-off | 66 |
| 3 m cut-off | 97 |
| **4 m cut-off** | **108** |
| 5 m cut-off | 102 |
| 6 m cut-off | 96 |
| 8 m cut-off | 92 |
| Shrub always first | 86 |
| Tree always first | 54 |

The NVIS_TERRAv0 shrubs among these taxa have a median herbarium height of 3 m, and its trees 5 m. Herbarium heights record size, not stem number, and most taxa NVIS_TERRAv0 calls shrub are multi-stemmed wattles 2–4 m tall. The NVIS team agreed that 4 m is what the data support.

### 4.13 Aquatic plants

- **Which plants** (7 December 2026). A plant is aquatic when any source records it as aquatic, floating or submerged (rare or occasional values excluded, as always). Aquatic records are not weighed against terrestrial records, because many sources never record where a plant grows. Semiaquatic records (swamps, seasonally wet ground) do not count.
- **Any growth form except woody.** Sedges, rushes, grasses, forbs and ferns can be aquatic. Trees, mallees and shrubs are not given aquatic; at this version only three native woody taxa have an aquatic record, each a single record. Seagrasses are scored seagrass, not aquatic.
- **Order of forms.** Aquatic plants take their own growth form first (forb, fern, sedge, rush, grass) and aquatic second; aquatic is the first form only when there is no other (agreed 1 December 2026).

### 4.14 Second growth form

A second form is given when a taxon's records also support another NVIS growth form:

- **Tree, mallee, shrub, forb and vine.** The next most commonly recorded of these that maps to a different NVIS growth form from the first. It is left out when the first form is recorded at least four times as often. Tree and shrub, and tree and mallee, ties keep the other form (sections 4.11, 4.12).
- **Heath shrubs** always get shrub, or vine for climbing Ericaceae (section 4.9).
- **Aquatic plants** always get aquatic, however few sources record it (section 4.13). The four-times rule does not apply, because many sources do not record aquatic habit.

## 5. Rules replaced

These rules were used in earlier versions and have been replaced. They are listed so that old outputs can be interpreted.

| Earlier rule | Replaced by |
| --- | --- |
| Heath shrubs from three genus lists, with a heath habitat and leaf length | Family, height and leaf area rule (4.9), 1 and 7 December 2026 |
| Heath height under 2 m | 2 m or less (4.9), 7 December 2026 |
| Subshrubs counted as shrubs | Subshrubs are forbs (4.10), 1 December 2026 |
| "Shrub or tree" ordered by a 2 m median height | 4 m (4.12), 7 December 2026 |
| Rushes as Juncaceae, Typhaceae, Xyridaceae, Iridaceae, *Lomandra* and APC Liliaceae | Genus list covering Liliaceae in the broad sense (4.5), 7 December 2026 |
| Chenopod shrubs as all Chenopodiaceae, with *Wilsonia* | 23 listed genera; *Wilsonia* a normal shrub (4.8), 1 December 2026 |
| Grasses with no tussock, rhizome or stolon records scored tussock grass by default | Other grass, kept apart from spreading other grasses (4.6), 7 December 2026 |
| Aquatic only when aquatic records outnumbered terrestrial; never sedges, rushes or plants with any woody record | Any aquatic record; any growth form except tree, mallee and shrub (4.13), 7 December 2026 |
| Mallee shrub when shrub records outnumber tree records (1 December 2026, replacing the 8 m rule by mistake) | 8 m rule reinstated (4.11), 8 December 2026 |
| "Tree or mallee" always tree | Mallee first when the median AVH height is 4 m or less (4.11), 8 December 2026 |
| Ericaceae heath only when 2 m or less with leaves under 225 mm² (temporary, 7 December) | All Ericaceae (4.9), 8 December 2026 |
| Centrolepidaceae as rushes | Forbs (4.5), 8 December 2026 |
| Listed woody and climbing genera (*Cordyline*, *Dracaena*, *Asparagus*, *Eustrephus*) as rushes | Keep their vine, shrub or tree form (4.5), 8 December 2026 |
| Former Liliaceae outside the genus list scored from their records | Rushes, unless vines or woody (4.5), 8 December 2026 |

## 6. Open questions

1. **Heath height for Myrtaceae, Fabaceae and Proteaceae.** Donna Lewis asked (8 December 2026) whether the 2 m limit should be 4 m, as for shrub or tree (4.12). The effect of 3 and 4 m is to be tested. NVIS_TERRAv0 cannot settle this, because it scores few heath shrubs.

## 7. Pending

- **AVH growth forms** (agreed 1 December 2026, not yet applied). For taxa whose records give "forb or shrub", or "shrub or tree" with no sense of priority, the first form will be taken from the modal growth form on AVH specimen sheets, once those records are available. The same records will be used to check the grasses scored `other grass` for lack of evidence (4.6). The tie rules in 4.10 and 4.12 will be revisited then, and this document updated.
- **Eucalypts not in EUCLID.** Brooker & Kleinig, and Hill (for the coolabah species), are the agreed sources for these.

## 8. Status at this version

- **Coverage.** All but six of the 25,117 native taxa (species, subspecies, varieties and forms, excluding phrase names and hybrids) have a growth form.
- **Agreement with NVIS_TERRAv0.** The crosswalk scores 1,454 of the 1,540 NVIS_TERRAv0 taxa; the rest are genus- or family-level names, or names still being updated. It disagrees on the first form for 310, and for 114 when the second form is counted. Most of the difference from earlier versions is mallees under 8 m that NVIS_TERRAv0 scores tree mallee (4.11).

**Implementation** (in `austraits.build-data.scraping.scripts`):

- `scripts/NVIS_AusTraits_growth_form_mapping_202610.qmd` is the crosswalk. It writes `outputs/NVIS_growthforms_APC_taxa_202611.csv`, the file for NVIS.
- `scripts/NVIS_growthform_review_202611.qmd` is the mismatch review for the NVIS team.
- The topic summaries are `outputs/NVIS_shrub_or_tree_height_cutoff_202612`, `outputs/NVIS_rushes_and_sedges_202612` and `outputs/NVIS_heath_shrubs_202612`.

*Data: AusTraits flora-extractions build 0c92ec32 (13 November 2026) and the Australian Plant Census of 14 January 2026.*
