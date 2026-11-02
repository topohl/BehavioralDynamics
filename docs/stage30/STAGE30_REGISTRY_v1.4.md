# Stage 30 registry v1.4 (companion to stage30_registry_v1.4.json; the JSON is authoritative)

**Status.** FROZEN 2026-11-02T19:46:11+0100. Re-registration of v1.0 on outcome version ov5; supersedes stage30_registry_v1.3.json (FROZEN 2026-10-26T20:57:30+0100 , sha256 365de4e94a6908afd457f209bb1aba265b6f7972ee2cccb84358e1bbb32484ac ; REAL run v1.3_0baf369 on outcome version ov4), stage30_registry_v1.2.json (FROZEN 2026-10-22T12:33:13+0200 , sha256 2e119a8e07748085fae19525f8dd12fb01d4d812b89507725e7183b8339f57c1 ; REAL run v1.2_30c7000 on outcome version ov3) and stage30_registry_v1.1.json (FROZEN 2026-10-19T17:59:48+0200 , sha256 236f98682a2d8f671601d7eb00ac67cba8a9cc3925c26d75cc23f661f085af1a ; REAL run v1.1_8f47527 on outcome version ov2), all re-registrations of stage30_registry_v1.0.json (FROZEN 2026-09-29T11:21:10+0200, sha256 5c252bf699bc0f517c5508854d710bbaa014d4b6fe98d128eb0071bde89dd05e ; REAL run v1.0_be71e2f on outcome version ov1).

**Reason.** erratum E16 (docs/BEHAVIOR_CONFIG_v1.0.0_ERRATA.md): the endpoint workbook was corrected upstream on 2026-11-02: the batch 1 corticosterone values of OQ754 and OQ764 are paired as the ELISA records pair them (the analysis had them crossed); no reference or threshold changes; OQ764 (batch 1 male, CC1) moves from SUS to RES .
**Decision.** user decisions 2026-11-02: pair the batch 1 corticosterone as recorded after the ELISA QC; 'Yes, full ov5 rerun' (every registered analysis on the new outcome) .

**Unchanged.** hypotheses, families, inference, measures, sensitivities, classification rules, populations other than their RES/SUS counts, run rules (the v1.0 companion STAGE30_REGISTRY_v1.0.md describes them).

**Changed.**

- Outcome: version ov5_b1_cort_pairing, CombZ table sha256 150181b62af13584f7fb47addaf60b72867176d67e3a3c31a48f0eb8abcb4a61.
- Stage 29 release: v105_dv2_968b595, bundle ebb_v105_20261102_5f0403e; reference table sha256 f447bbb6431565868816b4bf2259b40084d031a0cf1ad38976f64a2e345c597f.
- RES/SUS counts:

| population | v1.0 | v1.1 | v1.2 | v1.3 | v1.4 |
|---|---|---|---|---|---|
| SIS_CC1 | 4/6; 14/2; 7/9; 9/6; 7/8; 12/3; 53/34; RES/SUS counts only | 4/6; 14/2; 5/11; 9/6; 7/8; 12/3; 51/36; RES/SUS counts only | 4/6; 14/2; 6/10; 9/6; 7/8; 12/3; 52/35; RES/SUS counts only | 4/6; 14/2; 6/10; 9/6; 7/8; 12/3; 52/35; RES/SUS counts only | 5/5; 14/2; 6/10; 9/6; 7/8; 12/3; 53/34; RES/SUS counts only |
| COOKIE_SIS | RES 49, SUS 28 | RES 47, SUS 30 | RES 48, SUS 29 | RES 48, SUS 29 | RES 48, SUS 29 |
| COOKIE_SIS_F | RES 28, SUS 18 (B3 7/9, B4 9/6, B6 12/3) | RES 26, SUS 20 (B3 5/11, B4 9/6, B6 12/3) | RES 27, SUS 19 (B3 6/10, B4 9/6, B6 12/3) | RES 27, SUS 19 (B3 6/10, B4 9/6, B6 12/3) | RES 27, SUS 19 (B3 6/10, B4 9/6, B6 12/3) |
| COOKIE_SIS_M | RES 21, SUS 10 (B2 14/2, B5 7/8); within-batch RES-SUS information in males comes mainly from B5 because B2 has only 2 SUS | RES 21, SUS 10 (B2 14/2, B5 7/8); within-batch RES-SUS information in males comes mainly from B5 because B2 has only 2 SUS | RES 21, SUS 10 (B2 14/2, B5 7/8); within-batch RES-SUS information in males comes mainly from B5 because B2 has only 2 SUS | RES 21, SUS 10 (B2 14/2, B5 7/8); within-batch RES-SUS information in males comes mainly from B5 because B2 has only 2 SUS | RES 21, SUS 10 (B2 14/2, B5 7/8); within-batch RES-SUS information in males comes mainly from B5 because B2 has only 2 SUS |

**Outcome contact before this freeze.** the v1.0 to v1.3 REAL screens (runs v1.0_be71e2f, v1.1_8f47527, v1.2_30c7000 and v1.3_0baf369; outcome versions ov1 to ov4) were computed and seen; the RES/SUS labels of ov5 differ from those of ov4 for OQ764 only; no Stage 30 RES/SUS, Group or CombZ association on outcome version ov5 was computed or inspected .
