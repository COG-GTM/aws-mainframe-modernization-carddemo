import re
import shutil
import tempfile
import unittest
from pathlib import Path

import check_copybook_schema as c

MIGRATIONS = "modernization/{}-service/src/main/resources/db/migration"


class CopybookSchemaCheckTest(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp())
        self.addCleanup(shutil.rmtree, self.tmp)
        for rel in ("app/cpy", "app/cbl", "docs/migration/copybook-to-schema.md"):
            src = c.ROOT / rel
            dst = self.tmp / rel
            dst.parent.mkdir(parents=True, exist_ok=True)
            shutil.copytree(src, dst) if src.is_dir() else shutil.copy(src, dst)
        for svc in ("auth", "account", "card", "transaction", "batch"):
            shutil.copytree(c.ROOT / MIGRATIONS.format(svc), self.tmp / MIGRATIONS.format(svc))

    def edit(self, rel, old, new):
        path = self.tmp / rel
        text = path.read_text()
        self.assertIn(old, text)
        path.write_text(text.replace(old, new, 1))

    def errors(self):
        return c.check(self.tmp)[0]

    def test_repository_passes(self):
        errors, sections = c.check()
        self.assertEqual([], errors)
        self.assertEqual(12, len(sections))
        self.assertEqual(98, sum(len(s[4]) for s in sections))

    def test_missing_pic_row_fails(self):
        self.edit(c.DOC, "| `CUST-SSN` | `9(09)` | `ssn` | `BIGINT` | NOT NULL | N; personal data, never logged |\n", "")
        self.assertTrue(any("CUST-SSN" in e for e in self.errors()))

    def test_doc_type_differs_from_ddl_fails(self):
        self.edit(c.DOC, "| `curr_bal` | `NUMERIC(12,2)`", "| `curr_bal` | `NUMERIC(11,2)`")
        self.assertTrue(any("curr_bal documented as NUMERIC(11,2)" in e for e in self.errors()))

    def test_money_column_too_narrow_fails(self):
        self.edit(MIGRATIONS.format("account") + "/V2__account_vsam_tables.sql",
                  "curr_bal             NUMERIC(12,2)", "curr_bal             NUMERIC(11,2)")
        self.edit(c.DOC, "| `curr_bal` | `NUMERIC(12,2)`", "| `curr_bal` | `NUMERIC(11,2)`")
        self.assertTrue(any("S9(n)V99 needs NUMERIC(12,2)" in e for e in self.errors()))

    def test_key_without_c_collation_is_a_doc_mismatch(self):
        self.edit(MIGRATIONS.format("card") + "/V2__card_vsam_tables.sql",
                  'card_num             VARCHAR(16)   COLLATE "C"', "card_num             VARCHAR(16)")
        self.assertTrue(any("card_num documented as VARCHAR(16) COLLATE \"C\"" in e for e in self.errors()))

    def test_nullability_mismatch_fails(self):
        self.edit(c.DOC, "| `open_date` | `DATE` | null", "| `open_date` | `DATE` | NOT NULL")
        self.assertTrue(any("open_date documented NOT NULL" in e for e in self.errors()))

    def test_undocumented_column_fails(self):
        self.edit(MIGRATIONS.format("card") + "/V2__card_vsam_tables.sql",
                  "    version  ", "    extra_col            INTEGER,\n    version  ")
        self.assertTrue(any("extra_col is not documented" in e for e in self.errors()))

    def test_undocumented_table_fails(self):
        path = self.tmp / MIGRATIONS.format("card") / "V9__extra.sql"
        path.write_text("CREATE TABLE extra (\n    id                   BIGINT NOT NULL\n);\n")
        self.assertTrue(any("card.extra: table has no section" in e for e in self.errors()))

    def test_copybook_field_change_fails(self):
        self.edit("app/cpy/CVTRA03Y.cpy", "PIC X(50)", "PIC X(60)")
        self.assertTrue(any("TRAN-TYPE-DESC PIC X(50) != copybook X(60)" in e for e in self.errors()))

    def test_field_with_value_clause_is_still_required(self):
        self.edit("app/cpy/CVTRA03Y.cpy", "TRAN-TYPE-DESC                          PIC X(50).",
                  "TRAN-TYPE-DESC PIC X(50) VALUE SPACES.")
        self.assertEqual([], self.errors())
        self.edit(c.DOC, "| `TRAN-TYPE-DESC` | `X(50)` | `description` | `VARCHAR(50)` | null | T |\n", "")
        self.assertTrue(any("TRAN-TYPE-DESC" in e for e in self.errors()))

    def test_later_alter_table_is_applied(self):
        path = self.tmp / MIGRATIONS.format("card") / "V10__widen.sql"
        path.write_text("ALTER TABLE cards ALTER COLUMN embossed_name TYPE VARCHAR(60);\n")
        self.assertTrue(any("embossed_name documented as VARCHAR(50), DDL has VARCHAR(60)" in e
                            for e in self.errors()))
        path.write_text("ALTER TABLE cards ALTER COLUMN active_status SET NOT NULL;\n")
        self.assertTrue(any("active_status documented null, DDL NOT NULL" in e for e in self.errors()))
        path.write_text("ALTER TABLE cards RENAME COLUMN active_status TO status;\n")
        self.assertTrue(any("is not modelled" in e for e in self.errors()))

    def test_schema_qualified_and_multi_action_alters_are_applied(self):
        path = self.tmp / MIGRATIONS.format("transaction") / "V10__alter.sql"
        path.write_text("ALTER TABLE transaction.transactions ALTER COLUMN amt TYPE NUMERIC(13,2),"
                        " ALTER COLUMN source SET NOT NULL;\n")
        errors = self.errors()
        self.assertFalse(any("not modelled" in e for e in errors))
        self.assertTrue(any("amt documented as NUMERIC(11,2), DDL has NUMERIC(13,2)" in e for e in errors))
        self.assertTrue(any("source documented null, DDL NOT NULL" in e for e in errors))

    def test_create_if_not_exists_is_tracked(self):
        path = self.tmp / MIGRATIONS.format("card") / "V9__extra.sql"
        path.write_text("CREATE TABLE IF NOT EXISTS card.extra (\n    id                   BIGINT NOT NULL\n);\n")
        self.assertTrue(any("card.extra: table has no section" in e for e in self.errors()))

    def test_stored_field_cannot_be_marked_unmapped(self):
        self.edit(c.DOC, "| `CARD-EMBOSSED-NAME` | `X(50)` | `embossed_name` | `VARCHAR(50)` | null | T |",
                  "| `CARD-EMBOSSED-NAME` | `X(50)` | — | — | — | dropped |")
        self.assertTrue(any("CARD-EMBOSSED-NAME is not stored" in e for e in self.errors()))

    def test_only_listed_fields_use_rule_v(self):
        self.edit(c.DOC, "| `CARD-EMBOSSED-NAME` | `X(50)` | `embossed_name` | `VARCHAR(50)` | null | T |",
                  "| `CARD-EMBOSSED-NAME` | `X(50)` | — | — | — | V; not stored |")
        self.assertTrue(any("CARD-EMBOSSED-NAME is not stored" in e for e in self.errors()))

    def test_review_round_three_ddl_forms(self):
        path = self.tmp / MIGRATIONS.format("transaction") / "V10__alter.sql"
        path.write_text("ALTER TABLE transactions ALTER COLUMN amt TYPE NUMERIC(11,2) USING COALESCE(amt, ABS(0));\n"
                        "CREATE TABLE IF NOT EXISTS tran_types (\n    other                BIGINT NOT NULL\n);\n")
        self.assertEqual([], self.errors())
        path.write_text("ALTER TABLE card.cards ALTER COLUMN active_status SET NOT NULL;\n")
        card = self.tmp / MIGRATIONS.format("card") / "V10__alter.sql"
        card.write_text("ALTER TABLE card.cards ALTER COLUMN active_status SET NOT NULL;\n")
        path.unlink()
        self.assertTrue(any("card.cards: active_status documented null, DDL NOT NULL" in e for e in self.errors()))
        card.unlink()
        path.write_text("DROP TABLE IF EXISTS transaction.tran_types;\n")
        self.assertTrue(any("tran_types" in e for e in self.errors()))
        path.write_text("CREATE TABLE batch_window (\n    id                   BIGINT NOT NULL\n);\n")
        self.assertTrue(any("transaction.batch_window: table has no section" in e for e in self.errors()))

    def test_statements_apply_in_file_order_and_skip_comments(self):
        path = self.tmp / MIGRATIONS.format("transaction") / "V10__recreate.sql"
        path.write_text("DROP TABLE tran_types;\n"
                        "create table tran_types (type_cd VARCHAR(2) COLLATE \"C\" NOT NULL, description VARCHAR(50));\n"
                        "/* DROP TABLE tran_categories; */\n")
        self.assertEqual([], self.errors())
        path.write_text("alter table tran_types alter column description set not null;\n")
        self.assertTrue(any("description documented null, DDL NOT NULL" in e for e in self.errors()))
        path.write_text("CREATE UNLOGGED TABLE scratch (id BIGINT);\n")
        self.assertTrue(any("is not modelled" in e for e in self.errors()))

    def test_review_round_five(self):
        path = self.tmp / MIGRATIONS.format("transaction") / "V10__do.sql"
        path.write_text("DO $$ BEGIN ALTER TABLE tran_types ALTER COLUMN description SET NOT NULL; END $$;\n")
        self.assertTrue(any("is not modelled" in e for e in self.errors()))
        path.write_text("DROP TABLE tran_types;\n"
                        "CREATE TABLE tran_types (type_cd VARCHAR(2) COLLATE \"C\", description VARCHAR(50),"
                        " CONSTRAINT tran_types_pk PRIMARY KEY (type_cd));\n")
        self.assertEqual([], self.errors())
        path.unlink()
        self.edit("app/cpy/CVTRA03Y.cpy", "PIC X(50).", "\n                 PIC X(50).")
        self.assertEqual([], self.errors())
        self.edit("app/cpy/CVTRA03Y.cpy", "PIC X(50).", "PIC X(50).\n           05  TRAN-TYPE-NEW\n                 PIC X(02).")
        self.assertTrue(any("TRAN-TYPE-NEW" in e for e in self.errors()))

    def test_review_round_six(self):
        path = self.tmp / MIGRATIONS.format("transaction") / "V10__six.sql"
        path.write_text("COMMENT ON COLUMN tran_types.description IS 'a -- b';\n"
                        "ALTER TABLE tran_types ALTER COLUMN description SET NOT NULL;\n")
        self.assertTrue(any("description documented null, DDL NOT NULL" in e for e in self.errors()))
        path.write_text("COMMENT ON TABLE tran_types IS $$lookup table$$;\n"
                        "DROP TABLE tran_types; CREATE TABLE tran_types (type_cd VARCHAR(2) COLLATE \"C\","
                        " description VARCHAR(50), PRIMARY KEY(type_cd));\n")
        self.assertEqual([], self.errors())
        path.unlink()
        self.edit("app/cpy/CVTRA03Y.cpy", "           05  TRAN-TYPE-DESC                          PIC X(50).",
                  "           *> desc\n           05  TRAN-TYPE-DESC PIC X(50).")
        self.assertEqual([], self.errors())
        self.edit(c.DOC, "| `TRAN-MERCHANT-ZIP` | `X(10)` | `merchant_zip` | `VARCHAR(10)` | null | T |",
                  "| `TRAN-MERCHANT-ZIP` | `X(10)` | `merchant_zip` | `DATE` | null | T |")
        self.edit(MIGRATIONS.format("transaction") + "/V2__transaction_vsam_tables.sql",
                  "merchant_zip         VARCHAR(10)", "merchant_zip         DATE")
        self.assertTrue(any("only for fields converted by rule D" in e for e in self.errors()))

    def test_review_round_seven(self):
        path = self.tmp / MIGRATIONS.format("transaction") / "V10__seven.sql"
        path.write_text('DROP TABLE "tran_types";\n')
        self.assertTrue(any("no CREATE TABLE tran_types" in e for e in self.errors()), self.errors())
        path.unlink()
        self.edit("app/cpy/CVTRA03Y.cpy", "           05  TRAN-TYPE-DESC                          PIC X(50).",
                  "           05  TRAN-TYPE-DESC PICTURE IS X(50).\n           05  TRAN-TYPE-NEW PICTURE X(01).")
        errors = self.errors()
        self.assertTrue(any("TRAN-TYPE-NEW" in e for e in errors), errors)
        self.assertTrue(any("PIC fields ['TRAN-TYPE', 'TRAN-TYPE-DESC', 'TRAN-TYPE-NEW'" in e for e in errors), errors)

    def test_quoted_names_and_collation_spacing(self):
        path = self.tmp / MIGRATIONS.format("transaction") / "V10__eight.sql"
        path.write_text('ALTER TABLE tran_types ADD COLUMN "Version" BIGINT;\n')
        self.assertTrue(any("not modelled" in e or "undocumented" in e.lower() for e in self.errors()), self.errors())
        path.write_text('DROP TABLE tran_types; CREATE TABLE tran_types (type_cd VARCHAR(2) COLLATE\n  "C",'
                        " description VARCHAR(50), PRIMARY KEY(type_cd));\n")
        self.assertEqual([], self.errors())

    def test_value_literal_is_not_usage(self):
        self.edit("app/cpy/CVTRA03Y.cpy", "TRAN-TYPE-DESC                          PIC X(50).",
                  "TRAN-TYPE-DESC PIC X(50) VALUE 'BINARY'.")
        self.assertEqual([], self.errors())

    def test_usage_change_fails(self):
        self.edit("app/cpy/CVACT01Y.cpy", "ACCT-CURR-BAL                     PIC S9(10)V99.",
                  "ACCT-CURR-BAL                     PIC S9(10)V99 COMP-3.")
        self.assertTrue(any("ACCT-CURR-BAL" in e for e in self.errors()))

    def test_table_without_copybook_can_be_listed(self):
        path = self.tmp / MIGRATIONS.format("account") / "V9__postings.sql"
        path.write_text("CREATE TABLE account_ledger_example (\n    id                   BIGINT NOT NULL\n);\n")
        self.assertTrue(any("account.account_ledger_example: table has no section" in e for e in self.errors()))
        doc = self.tmp / c.DOC
        doc.write_text(doc.read_text() + "| `account.account_ledger_example` | posting ledger |\n")
        self.assertEqual([], self.errors())

    def test_type_rules(self):
        self.assertIsNone(c.type_rule_error("S9(09)V99", "NUMERIC(11,2)"))
        self.assertIsNone(c.type_rule_error("9(04)", "SMALLINT"))
        self.assertIsNone(c.type_rule_error("9(11)", "BIGINT"))
        self.assertIsNone(c.type_rule_error("X(26)", "CHAR(26)"))
        self.assertIsNone(c.type_rule_error("X(10)", "DATE"))
        self.assertIsNotNone(c.type_rule_error("9(05)", "SMALLINT"))
        self.assertIsNotNone(c.type_rule_error("X(10)", "VARCHAR(12)"))
        self.assertTrue(re.search("unsupported", c.type_rule_error("S9(04)", "INTEGER")))
        self.assertIsNone(c.type_rule_error("S9(10)V99 COMP-3", "NUMERIC(12,2)"))
        self.assertIsNotNone(c.type_rule_error("X(50)", "DATE"))


if __name__ == "__main__":
    unittest.main()
