# Consistency report

Open items only. Chart texts live in `R/10_emise.R` (Emise) and `R/09_bydleni.R` (Bydlení), not the JSON. Every
number below was checked against `chart_data/emise-*.csv`.

Tags: **[1]** sources · **[2]** wording · **[3]** table columns · **[4]** titles and subtitles · **[5]** data notes ·
**[6]** typography · **[7]** awkward phrasing · **[8]** "useless" comments · **[9]** confusing or wrong for readers

---

# Emise skleníkových plynů

**Done (2026-12-21):** CO₂, CO₂e, CH₄ and N₂O are written with subscripts everywhere. The reduction needed by 2030
is 10 Mt. "o třetinu vyšší než průměr EU" (9.41 vs 6.92 t). The electricity claim says "v objemu emisí na
obyvatele". "vyveze", "dovozcem". N₂O is oxid dusný; the factors are 28 (methane, IPCC AR5 as in the inventories) and
273 (N₂O, AR6). Terms: `na obyvatele`, `Roční emise`, `Emisní intenzita HDP`, `Česko`, `EU`. Units:
`Mt CO₂e`, `t CO₂e na obyvatele`, `t CO₂ na obyvatele`, `kg CO₂e na 1 000 Kč HDP`. Typos in the article and the
chart texts, including "Podrovné", "čekých" and "dálové vytápějí", plus the stale comment in `R/10_emise.R`.

## Article-wide
- **[2] `sektor` vs `odvětví`:** the front matter `description` says "podle odvětví", while the charts and text say
  "sektor".
- **[9] EDGAR is never introduced.** The text says "podle výpočtů EDGAR" and "celosvětový výpočet EDGAR". Name it
  once: "databáze EDGAR Evropské komise".

## Kolik skleníkových plynů emituje česká ekonomika?
- **[9] The −55 % target is EU-wide and net,** including land use and forests (LULUCF), and it isn't split by
  country. The chart excludes LULUCF. The data note should say that the line is 45 % of the chart's own 1990
  value. "Nulových emisí do roku 2050" → the official goal is "klimatické neutrality" (net zero).

### `emise-vyvoj`
- **[4] Subtitle** is long, and its CO₂e tooltip repeats the paragraph above it.
- **[5] Data note is empty.** The chart needs the definitions: no LULUCF, international flights included,
  consumption only from 2010, what the target line means. The suggestion in the comment covers most of it.

## International comparison paragraph
- **[9] "9. celosvětová příčka":** this is correct (1 135.9 t a person), but places 1, 2 and 4 are Curaçao,
  Sint Maarten and Trinidad and Tobago, which are refinery islands. "Mezi státy" would be fairer.
- **[9] "USA spolu s Kanadou a Austrálií … mají vyjma ropných států nejvyšší emise na obyvatele":** Mongolia
  (29.7 t) is above all three and isn't an oil state. Russia (17.9) and Kazakhstan (17.2) are around the USA
  (17.6). "Patří mezi země s nejvyššími emisemi" would hold.

### `emise-srovnani`
- **[4] Title:** the comment suggested "Emise na obyvatele ve srovnání s vybranými zeměmi", which puts the measure
  first like "Skladba emisí ve srovnání s vybranými zeměmi".

## Odkud pocházejí české emise?
- **[9] Soft spots:** industry fell to 29 % of 1990, so "méně než třetinu" is more precise than "na třetinu".
  Transport rose 1.85 times, so "téměř zdvojnásobily". Transport was above industry in 2024 by only 0.07 Mt
  (22.14 vs 22.07), which is within revisions, so "vyrovnaly se" would be safer.

### `emise-sektory`
- **[5] Data note** doesn't say that LULUCF is excluded or what `Ostatní` contains.

## Paragraph above `emise-sektory-detail`
- **[7] "(centrální výrobě)"** in brackets reads as an aside. The list of technologies mixes ";" and ":" and is
  hard to follow.
- **[9] "Při výrobě cementu a jiných chemických výrobků":** cement isn't a chemical product. → "Při výrobě cementu,
  vápna nebo v chemickém průmyslu".

### `emise-sektory-detail`
- **[5] Data note is empty.** It needs to say what `Ostatní` is in each sector and that heating excludes
  electricity and district heat (the suggestion in the comment).

### Note between the charts
- **[9]** The two sources also differ in year (2025 vs 2024), which is worth one more clause.

## Znamenalo snížení emisí zmenšení ekonomiky?
- **[9] "snížila téměř na čtvrtinu":** 56.4 → 15.5 kg on 1 000 Kč is 27 %, a little **over** a quarter. →
  "zhruba na čtvrtinu".
- **[9] "aby Česko dostálo svým závazkům":** the article never says what they are (EU −55 % is not a Czech
  commitment). Name them, or say "evropským cílům".

### `emise-hdp`
- **[7] Subtitle:** "Emise vyprodukované na tvorbu 1 000 Kč" is awkward. → "Emise skleníkových plynů na 1 000 Kč
  reálného HDP".
- **[5] Data note is empty.** It should say "ceny roku 2020" (glossary). Consumption emissions divided by Czech
  GDP mix two bases, and the chart should say so in one sentence.

---

## Bydlení (earlier review)

**Done:** everything for `bydleni-vlastnictvi`, `bydleni-dokoncene-byty`, `bydleni-dokoncene-orp`, `bydleni-stari`,
`bydleni-najem-cr`, `bydleni-najem-mzda-kraje`, `bydleni-cena-cr`, `bydleni-cena-mzdy` and `bydleni-cena-mzdy-kraje`.
For `bydleni-najem-mzda`, the phrasing and the wrong 2024 explanation; for `bydleni-najem-srovnani`, Ostrava, the
note, tab names and data note. `bydleni-najem-zmena-orp` is dropped.

**Left as decided:** `bydleni-najem-orp`, `bydleni-cena-okresy`, the 2012–2019 story in `bydleni-najem-mzda` and the
"Praha nad průměrem" comparison in `bydleni-najem-srovnani`. They're listed below for reference only.

---

# Bydlení

## Article-wide
- **Front matter:** `updated: 2026-11-26` is older than today's changes; update it when you publish.

## Left as decided (reference only)
- **`bydleni-najem-orp` [8]:** the "nájemné je dražší v oblastech s větší ekonomickou aktivitou" sentence repeats the map.
- **`bydleni-najem-orp` [9]:** the subtitle says "v roce 2026", but the map shows the latest quarter (Q3 2026).
- **`bydleni-najem-mzda` [8]/[9]:** the text doesn't mention the 2012–2019 fall from about 36 % to 28.5 %.
- **`bydleni-najem-srovnani` [9]:** "Praha je mírně nad průměrem" holds for the share of wage (40.8 % vs 39.1 %), not in Kč (25 600 vs 29 500). Brno, Ostrava, Mnichov and Turín aren't capitals.
- **`bydleni-cena-okresy` [9]:** the sentence compares rents by SO ORP with prices by okres.
- **`bydleni-cena-okresy` [5]:** the note doesn't say that okres Praha is the whole city.
