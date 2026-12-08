# mighty.standards (development version)

* `mighty_col_echo`, `mighty_col_rename` and `mighty_col_mutate` now take the
  parameters that mighty.metadata writes to `component.with`
  (NovoNordisk-OpenSource/mighty.metadata#115), and are `@type column`
  (breaking change) (#74).
* `mighty_col_echo`, `mighty_col_mutate`, `mighty_col_rename` and
  `mighty_init_domain` have real `@origin` and `@method` tags (#75).
* New component `mighty_merge_supp`: join a supplemental qualifier from one or
  more SUPP-- data sets, e.g. `SUPPDM.QVAL where QNAM="EFFICACY"` (#76).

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
