# Persistence

- `Sql` runs Petrol queries. `table/` holds one schema per table and nothing else. A table registers with the schema when its module is linked, so the library links whole (`-linkall`) and every program that opens the database creates every table.
- `repo/` has one module per table (singular: its `select`, `decode`, `values` shared by `insert` and `update`, and plainly named queries written out in Petrol) and one per store signature that needs more than one table (plural: aggregates and multi-table transactions).
- Load by relation, never one query per parent: an aggregate's parts come in one query per table for all loaded parents and are grouped by key; a link table joins to its far entity (alias the joined columns with `Expr.as_`); a reference to another aggregate is matched against that aggregate, loaded once.
- Rows decode through the wire decoders. Column names come from the wire model when it names the field, and are written inline otherwise.
- Localised text is rows: `text` holds its source language and `translation` one row per language. An owner references its text for its whole life; repos load every language and never take one, a save writes only the rows that changed, and a text is deleted only with its owner.
