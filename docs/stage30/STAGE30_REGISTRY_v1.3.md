# Stage 30 registry v1.3 (companion to stage30_registry_v1.3.json; the JSON is authoritative)

**Status.** FROZEN 2026-10-26T20:57:30+0100. Re-registration of v1.0 on outcome version ov4; supersedes stage30_registry_v1.2.json (FROZEN 2026-10-22T12:33:13+0200 , sha256 2e119a8e07748085fae19525f8dd12fb01d4d812b89507725e7183b8339f57c1 ; REAL run v1.2_30c7000 on outcome version ov3) and stage30_registry_v1.1.json (FROZEN 2026-10-19T17:59:48+0200 , sha256 236f98682a2d8f671601d7eb00ac67cba8a9cc3925c26d75cc23f661f085af1a ; REAL run v1.1_8f47527 on outcome version ov2), both re-registrations of stage30_registry_v1.0.json (FROZEN 2026-09-29T11:21:10+0200, sha256 5c252bf699bc0f517c5508854d710bbaa014d4b6fe98d128eb0071bde89dd05e ; REAL run v1.0_be71e2f on outcome version ov1).

**Reason.** erratum E15 (docs/BEHAVIOR_CONFIG_v1.0.0_ERRATA.md): the endpoint workbook was corrected upstream on 2026-10-26: every novel-object video was scored with the two objects held at fixed positions (their tracked keypoints could jump onto the other object during contact); the NOR component and CombZ of almost every animal change slightly and the CON thresholds move; no RES/SUS label changes .
**Decision.** user decision 2026-10-26: 'please do fixed object rescoring and adjust downstream analyses' (rerun every registered analysis on the new outcome) .

**Unchanged.** hypotheses, families, inference, measures, sensitivities, classification rules, populations other than their RES/SUS counts, run rules (the v1.0 companion STAGE30_REGISTRY_v1.0.md describes them).

**Changed.**

- Outcome: version ov4_fixed_objects, CombZ table sha256 25672ebd419419bc3842d2a7ca04301a1bed2494fb8c7994ad34b729da42f848.
- Stage 29 release: v104_dv2_6d81c73, bundle ebb_v104_20261026_4b651ac; reference table sha256 f1dd449f652715a0f357dc14591e90b6e3b0ed685b76df38c583f768d120d33c.
- RES/SUS counts:

| population | v1.0 | v1.1 | v1.2 | v1.3 |
|---|---|---|---|---|
| SIS_CC1 | 4/6; 14/2; 7/9; 9/6; 7/8; 12/3; 53/34; RES/SUS counts only | 4/6; 14/2; 5/11; 9/6; 7/8; 12/3; 51/36; RES/SUS counts only | 4/6; 14/2; 6/10; 9/6; 7/8; 12/3; 52/35; RES/SUS counts only | 4/6; 14/2; 6/10; 9/6; 7/8; 12/3; 52/35; RES/SUS counts only |
| COOKIE_SIS | RES 49, SUS 28 | RES 47, SUS 30 | RES 48, SUS 29 | RES 48, SUS 29 |
| COOKIE_SIS_F | RES 28, SUS 18 (B3 7/9, B4 9/6, B6 12/3) | RES 26, SUS 20 (B3 5/11, B4 9/6, B6 12/3) | RES 27, SUS 19 (B3 6/10, B4 9/6, B6 12/3) | RES 27, SUS 19 (B3 6/10, B4 9/6, B6 12/3) |
| COOKIE_SIS_M | RES 21, SUS 10 (B2 14/2, B5 7/8); within-batch RES-SUS information in males comes mainly from B5 because B2 has only 2 SUS | RES 21, SUS 10 (B2 14/2, B5 7/8); within-batch RES-SUS information in males comes mainly from B5 because B2 has only 2 SUS | RES 21, SUS 10 (B2 14/2, B5 7/8); within-batch RES-SUS information in males comes mainly from B5 because B2 has only 2 SUS | RES 21, SUS 10 (B2 14/2, B5 7/8); within-batch RES-SUS information in males comes mainly from B5 because B2 has only 2 SUS |

**Outcome contact before this freeze.** the v1.0, v1.1 and v1.2 REAL screens (runs v1.0_be71e2f, v1.1_8f47527 and v1.2_30c7000; outcome versions ov1, ov2 and ov3) were computed and seen; the RES/SUS labels of ov4 equal those of ov3; no Stage 30 CombZ association on outcome version ov4 was computed or inspected .
