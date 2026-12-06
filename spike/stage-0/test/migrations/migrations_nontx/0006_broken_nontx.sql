-- camavel: transaction=false
CREATE TABLE IF NOT EXISTS _nontx_step1_probe (id INTEGER);
ALTER TABLE no_such_table_for_nontx_test ADD COLUMN broken_col TEXT;
