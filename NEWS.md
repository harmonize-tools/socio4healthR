# socio4healthR (development version)

* New `s4h_code_from_rules()`: derive a code from conditions on several raw
  columns (first rule met wins), e.g. completed education from level, grade
  and title.
* `s4h_survey()` gains `derive_from_rules`, matching the new Python `Survey`
  field.
* Requires socio4health 1.1.2 (was 1.1.0): 1.1.1 adds both on the Python side,
  and 1.1.2 installs xlrd, needed for the IBGE .xls dictionaries (PNAD, PNAD
  Continua).
  Set the `S4H_SOCIO4HEALTH_VERSION` environment variable before loading
  socio4healthR to use another socio4health release.
* The data paper survey definitions, mappings and dictionaries ship in
  `inst/data_paper/`, with the `data_paper_workflow` vignette that uses them.

# socio4healthR 0.0.1

* Initial CRAN submission.
