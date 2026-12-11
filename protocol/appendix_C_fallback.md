# Appendix C. MPOG BP-03 specification (text record)

**Source.** MPOG measure specification BP-03, https://measures.mpog.org/Spec/Public/34.

**Access.** The page was read on 21 and 22 October 2026 with a web reader. On 22 October 2026, automated retrieval returned only a login form, so no copy of the page could be archived. The text below records what was displayed. Quotation marks mark wording reported verbatim by the reader; the other items are paraphrases.

**Version history.**
- Published 2019.
- Revisions concerning exclusions:
  - 6/21/2021: obstetric anaesthesia type phenotype considered; valid measure duration added.
  - 6/09/2022: new phenotype "Preop Blood Pressure Mean" used.
  - 7/12/2022: first in-room blood pressure added as a backup to the preoperative mean blood pressure.
- Last reviewed 9/26/2022; quality committee vote "Continue as is"; next review listed as 2025.

**Key definitions.**
- **Description:** intraoperative hypotension avoided, i.e. cumulative time with MAP below 65 mmHg "<15 minutes cumulatively".
- **Success criteria:**
  - "MAP <65mmHG that does not exceed cumulative time of 15 minutes", or
  - "MAP ≥65mmHG throughout case length".
- **Threshold:** 90%.
- **Inclusions:** all adult patients requiring anaesthesia. **Exclusions:** field blank.
- **Measure time period:** anaesthesia start to patient out of room.
  - The start is the first blood-pressure reading after the latest of anaesthesia start, patient in room and data-capture start.
  - The end is patient out of room, then data-capture end, then anaesthesia end.
  - Only valid MPOG cases are included.
- **Artefacts:** values come from the Blood Pressure Observations phenotype, which removes artefacts. If a minute has several values and one is an artefact, the valid value is used.
- **Two methods:** when two blood-pressure monitoring methods are present, "the higher MAP will be used to determine measure compliance".
- **Gaps:** "the last MAP prior to the gap will be applied for up to 5 minutes". At the end of the period, the carry-forward is limited to 5 minutes or the measure end time, whichever is shorter.
- **Provider attribution:** all providers on a case whose individual cumulative time below 65 mmHg exceeds 15 minutes.
