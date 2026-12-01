# swd_2026_12 — evaluation (tables only)
Evidence: decisions/swd_2026_12_decision_record.R reproduces every R01 number below (run on Steven's machine). Other candidates' screens ran in Claude's sandbox; none of their numbers reach the image.

## Step 0.5 screen — G2 (frozen rule: raw-share PC2 >= 15%; log-ratio secondary)
| candidate | PC2 raw | PC2 log-ratio | verdict | note |
|---|---|---|---|---|
| R01 WHO health financing (2023, n=175) | 30.7% | 11.6% | pass (POST-HOC: numbers seen before the rule) | 5.7% without the 36 countries >= 20% external |
| B2 Carbon Majors (2022, n=109) | 21.3% | 5.1% | pass | mixed-fuel producers 36.3%; 30 at a vertex |
| B3 UN votes (1980s-2010s) | 5.7-8.0% | — | fail | 1960s 22.9% |
| R02 avocado oil (foods / bottles) | 12.9% / 0.4% | — | fail | separation on PUFA alone (G4 fail too) |
| B1 OWID electricity mix (2021, n=199) | 8.1% | — | fail | checked after the rule froze |

## Step 2 — Evidence Scorecard: criteria DECLARED 2026-12-01 09:35 ET, before Phase 0 output
G4 (ternary necessary) is a NON-COMPENSATORY gate: fail = not selectable, whatever the scores.
| id | criterion | 3 | 2 | 1 |
|---|---|---|---|---|
| G4 | geometry necessity (gate) | pass: the finding needs the third component's position (paths or spread a 2-part or 1-axis chart can't show) | — | fail |
| E1 | evidence strength | effect a reader feels (>= 10 pts movement or a clear 2-D cluster split) | visible but modest | marginal |
| E2 | survives falsification | survives every row below | survives with a scoped claim | a row overturns it |
| E3 | originality (G5) | source hasn't published the finding or a ternary of it | published in another form | already the source's own figure |
| E4 | reader relevance (G6) | matters without the chart's novelty | niche but clear | needs the chart to be interesting |
| E5 | data integrity | Phase 0 clean or fully routed | a disclosure the image must carry | a constraint that touches the headline |

Falsification rows (declared now):
1. Instrument base rate FIRST: what does the database make typical? (R01: share of countries with any external funding; B2: share of entities single-fuel by construction of the entity list.)
2. One member: drop the largest contributor; does any aggregate claim survive?
3. Weighting: entity-level (unweighted) vs size-weighted composition, both printed.
4. Fixed panel: paths only on units present at both endpoints.
5. Absolute quantity: does normalisation hide a story that matters more (absolute spending / emissions)?
6. Population: R01 — is the externally financed group a meaningful population, not just the second dimension? B2 — do producer-level paths differ from the aggregate path?

## Step 2 — Evidence Scorecard: SCORED 2026-12-01 (after Phase 0; criteria above unchanged)
| criterion | R01 health financing | B2 Carbon Majors |
|---|---|---|
| G4 gate | **pass** — fixed panel (n=148): countries leave the private corner in TWO directions (others -> government 49.2->54.1%; 37 aid-dependent -> external 17.8->33.7%); dispersion rises 21.2->22.9% (divergence). Needs both dimensions | **borderline** — static spread is real (mixed PC2 36.3%) but sorted by type at corners/edges; the change is ONE edge: state-owned oil->gas (gas 27.1->40.3%, coal flat 5.9%). Paths are 1-D |
| E1 evidence | 3 — external share in the dependent group roughly doubled (+15.9 pts); private share fell in both groups (-9.5 / -6.6 pts) | 2 — SOE gas +13.2 pts; producers: gas share up 40 / down 22, coal share up 0; panel median move 8.1 pts |
| E2 falsification | 2 — base rate: 84.0% of countries take some external funding, 58.3% >= 1%; weighting: world (spend-weighted) external share 0.3% vs country mean 11.0% -> claim is about COUNTRIES, not money; absolute: the group is 0.4% of world spending (disclosure) | 2 — base rate: 8/8 nation states single-fuel coal BY CONSTRUCTION ("China (Coal)", "China (Cement)" split by commodity); one member: aggregate swing to coal is China (without: coal 26.0->23.7%, gas 25.6->32.0%); weighted coal 49.3% vs mean 32.4%; absolute: fossil total 22.3->36.5 Gt -> a "shift to gas" would read as progress |
| E3 originality | 2 — ONE: "external aid funds nearly a third" of low-income health spending (level published); the two-direction divergence and doubling not found as a published figure | 2 — Carbon Majors publishes concentration and state-owned growth; an SOE gas shift not checked yet |
| E4 relevance | 3 — aid cuts topical (claims must stop at 2023) | 3 — climate |
| E5 integrity | 3 — USD parts close exactly; no NA; coverage 153 (2000) -> 175 (2023) on the US$ basis (154/176 was the rounded % fields; corrected 2026-12-01 at Step 6), fixed panel used | 2 — entity list mixes companies and nation states; commodity-split China (disclosure on the image) |
| total (G4 gate first) | 13, gate passed | 11 if the gate passes on the static spread; paths fail G4 |

## Pre-Step-3 falsification (Steven, 2026-12-01): cohort definition
| check | result | consequence |
|---|---|---|
| cohort fixed by 2000 external share, t = 20% (n=13) | gov +8.0, private -2.4, external **-5.6** pts | the "aid-dependent group doubled its external share" result was selection on the outcome (group was defined at either end) |
| threshold sweep t = 5-30% (2000 baseline) | external change in the baseline cohort +3.0 (t=5%) to -5.9 (t=25%); "others" +5.8 to +6.3 | no stable two-group divergence; KILLED as framed |
| turnover | 16 entrants (<10% in 2000 -> >=20% in 2023), 2 leavers (>=20% -> <10%) | external funding spread to NEW countries; several 2000-dependent countries moved to government (Gambia -61, Rwanda -9, Botswana -10 pts external) |
| invariant | domestic private share fell in both baseline cohorts (-3.8 / -8.1 pts at t=10%) | survives |
| private vs out-of-pocket | OOP ~ 82-84% of domestic private in 2023; OOP fell 37.2->32.7% / 40.5->32.4% | copy names out-of-pocket at the mark; "private" stays the corner (revenue source) |
| dispersion | 21.2 -> 22.9% (fixed panel n=148) | weak; "divergence" not a headline |

## Step 3 — 20-concept sweep (5 lenses x 4), ternary-constrained
Mirror tally (archive headers, last 10 shipped heroes): 6 common-axis position (TT W47, MM W47, MM W46, TT W44, MM W44, TT W43), 3 table/ledger/matrix (TT W48, MM W48, TT W45), 1 unit (MM W45). Last 4: 2 table/ledger, 2 bars. A ternary is in none of these families (Datsuzoku by the prompt); the tally's question moves INSIDE the triangle: is plain dots-in-a-triangle the available reflex?
Wild-card adaptation: "the plain dot-in-a-triangle scatter is unavailable".
| # | lens | concept | status |
|---|---|---|---|
| 1 | story | Households' retreat: out-of-pocket share fell almost everywhere (invariant) | finalist (as the frame) |
| 2 | story | Different destinations: what replaced household payments, country by country (government for most, foreign money for 16 newcomers) | **finalist** |
| 3 | story | Turnover of dependence: 16 entrants vs graduates (Gambia, Rwanda, Botswana) | **finalist** |
| 4 | story | Aggregate vs country: spend-weighted world sits at 0.3% external; the average country at 11% | layer, not hero |
| 5 | unit | position: 2023 cross-section | rejected: shows where, not what replaced what |
| 6 | unit | delta: 2000 -> 2023 arrows per country | **finalist geometry** |
| 7 | unit | extreme: the 12 biggest movers, named | layer |
| 8 | unit | two centroids (weighted vs unweighted) | layer for #4 |
| 9 | structure | connection: yearly path lines | rejected: 2020-22 external spike is the COVID surge (ONE) -> foregrounds a transient |
| 10 | structure | enclosure: hulls by income group 2000 vs 2023 | **rejected: no income/region field; today's grouping applied to 2000 is anachronistic** |
| 11 | structure | density: 2000 vs 2023 kernel density | rejected: n=148 too thin for a density surface; hides the named newcomers |
| 12 | structure | sequence: 2000 / 2010 / 2023 panels | consider (progressive reveal) |
| 13 | reader | direct-labelled arrows, a few named countries | with #6 |
| 14 | reader | small multiples by region | rejected (same reason as #10) |
| 15 | reader | annotation-led single triangle, three destination zones | with #6 |
| 16 | reader | progressive reveal: 2000 dots -> 2023 dots -> arrows | consider |
| 17 | wild | tricolor choropleth with triangle legend | **rejected: small island states (Tuvalu, Niue, Micronesia) vanish at map scale but sit in the external corner** |
| 18 | wild | hexbin field of where countries live, 2000 vs 2023 | rejected: same thinness as #11 |
| 19 | wild | vector field: mean movement per triangle cell ("currents") | **finalist** |
| 20 | wild | arrows coloured by destination (largest gain: government vs foreign vs private) | **finalist** |
Rejection gate: #10/#14 (missing field + anachronism), #9 (transient), #17 (population fidelity: map area hides the external corner) — structurally different, data reasons.
Narrowed: story #2 (with #1 as frame, #3 as possible beat) x geometry {#6/#20 destination-coloured arrows, #19 vector field}; #4 as a possible layer.

## Vector-field admission rule — DECLARED 2026-12-01 10:03 ET, before computing
Grid: the triangle split into 16 equal sub-triangles (side 1/4) by 2000 position. A cell is "coherent" when it holds >= 5 countries AND the mean resultant length of their unit displacement vectors R >= 0.70 (1 = all one direction). The vector field may be rendered only if coherent cells hold >= 75% of the 148 countries; otherwise it is not rendered (averaging would hide opposing moves).
Result: coherent cells hold 13 of 148 countries (8.8%); the largest cell (48 countries) has R = 0.60, the second (38) R = 0.17. **Vector field NOT rendered** (rule above).

## Country counts behind the copy (fixed panel n=148, 2000 -> 2023)
| measure | count |
|---|---|
| domestic private share fell (any / > 2 pts / > 5 pts) | 111 / 95 / 76 |
| domestic private share rose > 2 pts / > 5 pts | 32 / 25 |
| out-of-pocket share fell (any / > 2 pts); rose > 2 pts | 109 / 99; 29 |
| of the 95 with private down > 2 pts, larger share gain: government / foreign | 62 / 33 |
"Almost everywhere" is NOT supported -> "in three of four countries" (111/148 = 75%). A third direction exists: 25 countries' private share rose > 5 pts.

## Step 4.5 narrative test
| element | wording |
|---|---|
| reader's prior | health systems are moving toward government funding (the universal-coverage story) |
| status of prior | TRUE for most countries whose household share fell (62 of 95) -> correction is about unevenness, not exceptions |
| corrected belief | households' share fell in three of four countries, but the share that grew instead differs: usually government, often foreign funding; and a quarter of countries moved back toward private payment |
| question headline | When households pay a smaller share of health spending, whose share grows? |
| answer headline (provisional) | Households pay a smaller share of health spending in three of four countries. Whose share grew instead depends on the country |
| geometry resolves? | arrows: yes, if three directions are legible (C4/C6 decide); vector field: excluded by its admission rule |
Share-based wording only: never "replaced", "picked up", "substituted".

## Step 5 cheap-render rule — to be FROZEN on Steven's approval (no render exists)
Candidates (one finding, two geometries):
- A1: one triangle, 148 straight arrows (2000 -> 2023) coloured by the source whose share grew most; others grey.
- A2: three small triangles (one per destination: government / foreign / private), each highlighting its arrows over the other countries in grey; same scales.
Criteria (pass/fail, full-size composition): C1 comprehension (three sources + direction of change read without the caption); C2 population fidelity (no aggregation hides opposing moves); C3 temporal fidelity (marks read as 2000->2023 endpoints, not a traced path; a cue says so); C4 geometry necessity (the different directions are visible as directions); C5 claim fidelity (shares not readable as spending amounts); C6 readability (main finding identifiable at full size; 400 px = downscaled diagnostic only).
Outcomes: both pass -> tie-break within the finding (fewer text elements needed to decode); one passes -> it advances; none -> scaffold defects fixed once across both and re-rendered, encoding failures stand -> change the encoding, never the criteria. Identical scaffolding (palette, triangle size, labels, export).
**FROZEN 2026-12-01 10:06 ET (Steven)**, with two refinements: (1) tie-break counts only the elements needed to decode the GEOMETRY (keys, corner labels, direction labels, cues), not headline/annotation words; (2) direction labels identical in both candidates: "government grew most", "foreign funding grew most", "private grew most". Classification over all 148: the source with the largest share change, 2000 -> 2023.

## Step 5 — cheap render verdicts (full-size composition; frozen rule)
Classification over all 148 (largest share change 2000->2023): government 74, foreign 45, private 29.
Scaffold defect fixed once before verdicts (logged by timing): A2 corner labels of adjacent panels collided -> panel spacing widened; A1 unaffected.
| criterion | A1 one triangle | A2 three triangles |
|---|---|---|
| C1 comprehension | pass for foreign arrows; base arrows unreadable | pass (headings name the direction; corners labelled) |
| C2 population fidelity | **fail** — opposing gov-led (leftward) and private-led (rightward) arrows overplot on the bottom edge | pass — directions separated, all 148 kept as grey context |
| C3 temporal fidelity | pass (cue) | pass (cue) |
| C4 geometry necessity | partial | pass — arrows point to their corner in each panel (left / up / right) |
| C5 claim fidelity | pass (cue) | pass (cue) |
| C6 readability | **fail** — the government vs private split is a smear at the base | pass |
Verdict: **A2 advances** (only candidate passing all six); A1 dies on C2 and C6. Tie-break not needed.
Design note for Step 6 (not a headline): government- and private-led movement mostly slides along the government-private edge (near-zero foreign); the triangle's interior is the foreign-funding story.

## Classification robustness (all 148, largest share gain 2000->2023)
| check | result |
|---|---|
| exact ties | 0 |
| near-ties (top two gains within 1 pt) | 5 (government 3, private 2) |
| largest gain < 2 pts / < 5 pts | 6 / 31 (gov 18, private 7, foreign 6 under 5 pts) |
| largest gain >= 5 pts | 117: government 56, foreign 39, private 22 |
Open for Step 6 (Steven): show small movers (< 5 pts) as muted marks inside their panel, or keep 74/45/29 with a disclosure. Decide before copy uses the counts.

## Step 7 — iteration 1 (approved by Steven 2026-12-01 14:45)
| change | decision / evidence |
|---|---|
| worked example on one real arrow (rule declared before rendering) | government panel; government share +5 pts or more; foreign share >= 5% at both ends; arrow length nearest the median of ALL 74 government-panel arrows (median 0.124; 15 eligible) -> **Suriname** (government 48.4% -> 62.0%, foreign 14.4% -> 5.2%, length 0.120) |
| example note placement | inside the triangle overlapped two arrows; a background halo broke the long vertical arrow into two pieces (misread risk: a stub reads as a separate country) -> note moved outside the left edge with a leader |
| edge label "Bottom edge: 0% foreign funding" | labels the EDGE (true by geometry). 20 countries exactly 0% foreign in 2023; of the 51 government-panel countries under 5% foreign at both ends, 15 are exactly 0 and 36 under 1% |
| subtitle | "darker arrows: that share rose 5 points or more" (fixes "gained" ambiguity); instructional clause shortened; 111 of 148 kept as the supporting line |
| not done (held) | start dots; separate how-to-read diagram |
Test for iteration 1 (Steven): can a reader read an unlabelled arrow's direction after the one labelled example?
| Mac run of iteration 1 (Steven, 14:52) | `hero guards: all passed`; title 6.91 in (Big Shoulders) of 12.17 in; PNG 4160 x 2240 -> hero + decision-record templates LOCALLY VERIFIED |
| iteration 1b: subtitle | "Each arrow shows how a country's mix of health funding changed from 2000 to 2023. Moving toward a corner means a larger share from that source." (teaches movement, not just position) |
| iteration 1b: isolate the example — halo behind year tags | **rejected at full size**: the "2023" halo cut a neighbouring arrow into a headless shaft + a short headed stub; "2000" left a fragment (population-fidelity misread) |
| iteration 1b: isolate the example — kept | background-coloured casing under the Suriname arrow (cuts nothing); year tags replaced by ONE open dot at Suriname's 2000 position, explained in the note ("dot = 2000, arrowhead = 2023") |
