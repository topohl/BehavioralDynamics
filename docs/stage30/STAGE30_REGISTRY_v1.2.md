# Stage 30 registry v1.2 (companion to stage30_registry_v1.2.json; the JSON is authoritative)

**Status.** FROZEN 2026-10-22T12:33:13+0200. Re-registration of v1.0 on outcome version ov3; supersedes stage30_registry_v1.1.json (FROZEN 2026-10-19T17:59:48+0200 , sha256 236f98682a2d8f671601d7eb00ac67cba8a9cc3925c26d75cc23f661f085af1a ; REAL run v1.1_8f47527 on outcome version ov2), itself a re-registration of stage30_registry_v1.0.json (FROZEN 2026-09-29T11:21:10+0200, sha256 5c252bf699bc0f517c5508854d710bbaa014d4b6fe98d128eb0071bde89dd05e ; REAL run v1.0_be71e2f on outcome version ov1).

**Reason.** erratum E14 (docs/BEHAVIOR_CONFIG_v1.0.0_ERRATA.md): the endpoint workbook was corrected upstream on 2026-10-21 (adrenals with only a piece missing or broken and OR414's spleen scored again); CombZ changes for 57 females and OQ764, and RES/SUS for OR434 among the RFID animals .
**Decision.** user decisions 2026-10-21/22: narrowed organ exclusions; rerun every registered analysis on the new outcome (scope 'Everything, as last week') .

**Unchanged.** hypotheses, families, inference, measures, sensitivities, classification rules, populations other than their RES/SUS counts, run rules (the v1.0 companion STAGE30_REGISTRY_v1.0.md describes them).

**Changed.**

- Outcome: version ov3_organ_exclusions, CombZ table sha256 ac6d66932dc5d4a21874c441dad00d1625a343873859c47a33ac2e10a94f0a0a.
- Stage 29 release: v103_dv2_78a6c60, bundle ebb_v103_20261022_26de745; reference table sha256 232446be282a8821114a1b5175462db9c073a36608b61aadc546de78c4a4020f.
- RES/SUS counts:

| population | v1.0 | v1.1 | v1.2 |
|---|---|---|---|
| SIS_CC1 | 4/6; 14/2; 7/9; 9/6; 7/8; 12/3; 53/34; RES/SUS counts only | 4/6; 14/2; 5/11; 9/6; 7/8; 12/3; 51/36; RES/SUS counts only | 4/6; 14/2; 6/10; 9/6; 7/8; 12/3; 52/35; RES/SUS counts only |
| COOKIE_SIS | RES 49, SUS 28 | RES 47, SUS 30 | RES 48, SUS 29 |
| COOKIE_SIS_F | RES 28, SUS 18 (B3 7/9, B4 9/6, B6 12/3) | RES 26, SUS 20 (B3 5/11, B4 9/6, B6 12/3) | RES 27, SUS 19 (B3 6/10, B4 9/6, B6 12/3) |
| COOKIE_SIS_M | RES 21, SUS 10 (B2 14/2, B5 7/8); within-batch RES-SUS information in males comes mainly from B5 because B2 has only 2 SUS | RES 21, SUS 10 (B2 14/2, B5 7/8); within-batch RES-SUS information in males comes mainly from B5 because B2 has only 2 SUS | RES 21, SUS 10 (B2 14/2, B5 7/8); within-batch RES-SUS information in males comes mainly from B5 because B2 has only 2 SUS |

**Outcome contact before this freeze.** the v1.0 REAL screen (run v1.0_be71e2f, outcome version ov1) and the v1.1 REAL screen (run v1.1_8f47527, outcome version ov2) were computed and seen; no Stage 30 RES/SUS, Group or CombZ association on outcome version ov3 was computed or inspected .
