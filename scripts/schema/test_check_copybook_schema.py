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

    def test_type_rules(self):
        self.assertIsNone(c.type_rule_error("S9(09)V99", "NUMERIC(11,2)"))
        self.assertIsNone(c.type_rule_error("9(04)", "SMALLINT"))
        self.assertIsNone(c.type_rule_error("9(11)", "BIGINT"))
        self.assertIsNone(c.type_rule_error("X(26)", "CHAR(26)"))
        self.assertIsNone(c.type_rule_error("X(10)", "DATE"))
        self.assertIsNotNone(c.type_rule_error("9(05)", "SMALLINT"))
        self.assertIsNotNone(c.type_rule_error("X(10)", "VARCHAR(12)"))
        self.assertTrue(re.search("unsupported", c.type_rule_error("S9(04)", "INTEGER")))


if __name__ == "__main__":
    unittest.main()
