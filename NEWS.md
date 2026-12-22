# mighty.standards (development version)

* `mighty_col_echo`, `mighty_col_rename` and `mighty_col_mutate` (breaking
  change) (#74):
  * take the parameters that mighty.metadata writes to `component.with`
    (NovoNordisk-OpenSource/mighty.metadata#115): `domain`, `column` and
    `source_column`, and for `mighty_col_echo` also `source_domain` and `by`.
    The old parameters (`rename_var`, `source_var`, `join_dataset`,
    `select_expr`, `by_vars`, `needs_rename`, `output_var`, `var_to_add`) are
    removed.
  * are `@type column` with `@depends` and `@outputs`, instead of
    `@type internal`.
  * need a {mighty} that renders them from `component.with`
    (NovoNordisk-OpenSource/mighty#103).
* `mighty_col_echo`, `mighty_col_mutate`, `mighty_col_rename` and
  `mighty_init_domain` have `@origin Predecessor` instead of `Not Available`.
  The `mighty_col_*` components also have a `@method` for the source column
  instead of `Not applicable` (#75).
* New component `mighty_merge_supp` (#76):
  * joins a supplemental qualifier from one or more SUPP-- data sets into the
    current domain, for `method: SUPPDM.EFFICACY.QVAL` in the specification.
  * converts the source column to a required `type` (`character`, `integer`,
    `double` or `logical`); the conversion must be lossless.
  * has `@origin Predecessor` and a `@method` such as
    `SUPPDM.QVAL where QNAM="EFFICACY"`.
  * needs a {mighty} that renders it from `component.with`
    (NovoNordisk-OpenSource/mighty#104).
  * adds {rlang} to `Imports`.

# mighty.standards 0.1.0

* Initial release (#13).
* Compatible with:
  * mighty <= 0.1.0
  * mighty.component <= 0.2.0
  * mighty.metadata <= 0.2.1
* Standard components:
  * `mighty_read_data`: read source data.
  * `mighty_init_domain`: initialize ADaM domain.
  * `mighty_col_echo`: echo column from another domain.
  * `mighty_col_mutate`: copy column.
  * `mighty_col_rename`: rename column.
  * `mighty_filter_domain`: filter ADaM domain.
  * `mighty_write_data`: persist ADaM dataset.
