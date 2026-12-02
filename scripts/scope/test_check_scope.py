"""Unit tests for the scope.md coverage check (plan step s1.4)."""
import json
import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import check_scope as cs  # noqa: E402

INV = {
    "programs": [{"name": "CBTRN02C"}, {"name": "COSGN00C"}],
    "maps": [{"name": "COSGN00"}],
    "jobs": [{"name": "POSTTRAN"}],
    "procs": [{"name": "REPROC"}],
    "datasets": {"vsam": [{"dsn": "AWS.M2.CARDDEMO.ACCTDATA.VSAM.KSDS"}]},
    "assembler": [{"name": "MVSWAIT"}],
}

GOOD = """
## 1. Scope

| Program | Kind | Disposition |
|---|---|---|
| CBTRN02C | batch | Port |
| COSGN00C | online | Port |

| Mapset | Program | Disposition |
|---|---|---|
| COSGN00 | COSGN00C | Port |

| Job | Disposition |
|---|---|
| POSTTRAN | Port |

| Proc | Disposition |
|---|---|
| REPROC | Replace |

| Cluster | Disposition |
|---|---|
| AWS.M2.CARDDEMO.ACCTDATA.VSAM.KSDS | Port |

| Routine | Disposition |
|---|---|
| MVSWAIT | Replace |

| Item | Why |
|---|---|
| CDV1 | not a disposition table, ignored |
"""


class CheckScope(unittest.TestCase):
    def test_complete_scope_passes(self):
        errors, counts = cs.check(INV, GOOD)
        self.assertEqual(errors, [])
        self.assertEqual(counts["program"], 2)

    def test_missing_program_fails(self):
        errors, _ = cs.check(INV, GOOD.replace("| COSGN00C | online | Port |\n", ""))
        self.assertIn("program COSGN00C from the inventory is missing from the Program table", errors)

    def test_mapset_row_does_not_cover_program(self):  # COSGN00C appears in the Mapset row's Program column only
        text = GOOD.replace("| COSGN00C | online | Port |\n", "")
        self.assertTrue(any("COSGN00C" in e for e in cs.check(INV, text)[0]))

    def test_bad_disposition_fails(self):
        errors, _ = cs.check(INV, GOOD.replace("| POSTTRAN | Port |", "| POSTTRAN | Maybe |"))
        self.assertTrue(any("POSTTRAN: disposition 'Maybe'" in e for e in errors))

    def test_duplicate_and_unknown_rows_fail(self):
        text = GOOD.replace("| POSTTRAN | Port |", "| POSTTRAN | Port |\n| POSTTRAN | Drop |\n| NOSUCHJOB | Drop |")
        errors, _ = cs.check(INV, text)
        self.assertIn("POSTTRAN is listed 2 times in the Job table", errors)
        self.assertIn("Job table lists NOSUCHJOB, which is not an inventory job", errors)

    def test_program_listed_as_job_fails(self):
        errors, _ = cs.check(INV, GOOD.replace("| POSTTRAN | Port |", "| POSTTRAN | Port |\n| CBTRN02C | Port |"))
        self.assertIn("Job table lists CBTRN02C, which is not an inventory job", errors)

    def test_tables_outside_section_one_do_not_count(self):
        program_table = "| Program | Kind | Disposition |\n|---|---|---|\n| CBTRN02C | batch | Port |\n| COSGN00C | online | Port |\n"
        text = GOOD.replace(program_table, "") + "\n## 4. Sign-off\n\n" + program_table
        errors, _ = cs.check(INV, text)
        self.assertIn("program CBTRN02C from the inventory is missing from the Program table", errors)

    def test_heading_with_closing_hashes_is_section_one(self):
        self.assertEqual(cs.check(INV, GOOD.replace("## 1. Scope", "## 1. Scope ##"))[0], [])

    def test_scope_notes_heading_is_not_section_one(self):
        self.assertEqual(cs.check(INV, "## 1. Scope notes\n\ntext\n\n" + GOOD)[0], [])

    def assert_only_jobs_missing(self, text):
        errors, _ = cs.check(INV, text)
        self.assertIn("job POSTTRAN from the inventory is missing from the Job table", errors)
        self.assertTrue(all(e.startswith("job ") for e in errors), errors)

    def job_table(self):
        return GOOD[GOOD.index("| Job |"):GOOD.index("| Proc |")]

    def test_shorter_fence_inside_longer_fence_does_not_close_it(self):
        self.assert_only_jobs_missing(GOOD.replace(self.job_table(), "````\n```\n" + self.job_table() + "````\n"))

    def test_backtick_fence_inside_tilde_fence_does_not_close_it(self):
        self.assert_only_jobs_missing(GOOD.replace(self.job_table(), "~~~\n```\n" + self.job_table() + "~~~\n"))

    def test_fence_with_trailing_text_does_not_close_it(self):
        self.assert_only_jobs_missing(GOOD.replace(self.job_table(), "```\n" + self.job_table() + "``` x\n```\n"))

    def test_unclosed_fence_hides_the_rest(self):
        errors, _ = cs.check(INV, GOOD.replace(self.job_table(), "```\n" + self.job_table()))
        self.assertIn("job POSTTRAN from the inventory is missing from the Job table", errors)

    def test_heading_inside_fence_does_not_end_section_one(self):
        self.assertEqual(cs.check(INV, GOOD.replace(self.job_table(), "```\n## 2. Example\n```\n\n" + self.job_table()))[0], [])

    def test_scope_heading_inside_fence_is_not_section_one(self):
        errors, _ = cs.check(INV, GOOD.replace("## 1. Scope", "```\n## 1. Scope\n```\n## 1b. Other"))
        self.assertTrue(errors)

    def test_fence_between_tables_still_ends_the_first_table(self):
        self.assertEqual(cs.check(INV, GOOD.replace("\n| Proc |", "```\nx\n```\n| Proc |", 1))[0], [])

    def test_html_comment_hides_a_table(self):
        self.assert_only_jobs_missing(GOOD.replace(self.job_table(), "<!--\n" + self.job_table() + "-->\n"))

    def test_only_the_first_scope_section_counts(self):
        text = GOOD.replace(self.job_table(), "") + "\n## 2. Other\n\n## 1. Scope\n\n" + self.job_table()
        self.assert_only_jobs_missing(text)

    def test_indented_code_comment_marker_is_not_a_comment(self):
        self.assertEqual(cs.check(INV, GOOD.replace("\n| Proc |", "\n    <!--\n\n| Proc |", 1))[0], [])

    def test_heading_with_leading_spaces_ends_section_one(self):
        self.assert_only_jobs_missing(GOOD.replace(self.job_table(), "") + "\n ## 2. Other\n\n" + self.job_table())

    def test_blank_first_cell_does_not_shift_the_row(self):
        errors, _ = cs.check(INV, GOOD.replace("| POSTTRAN | Port |", "|| POSTTRAN | Port |"))
        self.assertIn("job POSTTRAN from the inventory is missing from the Job table", errors)

    def test_tables_in_code_fences_do_not_count(self):
        job_table = "| Job | Disposition |\n|---|---|\n| POSTTRAN | Port |\n"
        errors, _ = cs.check(INV, GOOD.replace(job_table, "```\n" + job_table + "```\n"))
        self.assertIn("job POSTTRAN from the inventory is missing from the Job table", errors)

    def test_aligned_separator_counts_and_malformed_separator_does_not(self):
        aligned = GOOD.replace("| Job | Disposition |\n|---|---|", "| Job | Disposition |\n|:---|:---:|")
        self.assertEqual(cs.check(INV, aligned)[0], [])
        broken = GOOD.replace("| Job | Disposition |\n|---|---|", "| Job | Disposition |\n|---|")
        self.assertIn("job POSTTRAN from the inventory is missing from the Job table", cs.check(INV, broken)[0])

    def test_repository_scope_md_covers_inventory(self):
        with open(cs.INVENTORY) as f:
            inv = json.load(f)
        with open(cs.SCOPE) as f:
            errors, counts = cs.check(inv, f.read())
        self.assertEqual(errors, [])
        self.assertEqual((counts["program"], counts["mapset"], counts["job"]), (31, 17, 38))


if __name__ == "__main__":
    unittest.main()
