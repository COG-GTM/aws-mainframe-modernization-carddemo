import shutil
import tempfile
import unittest
from pathlib import Path

import check_architecture as ca


class CheckArchitectureTest(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp())
        for rel in (ca.ARCH, ca.INVENTORY):
            (self.tmp / rel).parent.mkdir(parents=True, exist_ok=True)
            shutil.copy(ca.ROOT / rel, self.tmp / rel)
        for name in ("inventory.md", "prior-work-lessons.md"):
            shutil.copy(ca.ROOT / "docs/migration" / name, self.tmp / "docs/migration" / name)
        shutil.copytree(ca.ROOT / ca.ADR_DIR, self.tmp / ca.ADR_DIR)

    def tearDown(self):
        shutil.rmtree(self.tmp)

    def edit(self, rel, old, new):
        path = self.tmp / rel
        text = path.read_text()
        self.assertIn(old, text)
        path.write_text(text.replace(old, new, 1))

    def test_repository_docs_pass(self):
        errors, summary = ca.check(ca.ROOT)
        self.assertEqual(errors, [])
        for label, (ok, total) in summary.items():
            self.assertEqual(ok, total, label)
            self.assertGreater(total, 0, label)

    def test_missing_program_is_reported(self):
        self.edit(ca.ARCH, "| CBTRN01C | batch |", "| XXTRN01C | batch |")
        errors, _ = ca.check(self.tmp)
        self.assertIn("programs: CBTRN01C from the inventory is not allocated", errors)
        self.assertIn("programs: XXTRN01C is not in the inventory", errors)

    def test_duplicate_dataset_is_reported(self):
        self.edit(ca.ARCH, "| AWS.M2.CARDDEMO.TRANTYPE.VSAM.KSDS |", "| AWS.M2.CARDDEMO.TRANCATG.VSAM.KSDS |")
        errors, _ = ca.check(self.tmp)
        self.assertIn("VSAM datasets: AWS.M2.CARDDEMO.TRANCATG.VSAM.KSDS allocated 2 times", errors)

    def test_unknown_paragraph_is_reported(self):
        self.edit(ca.ARCH, "COACTUPC `9700-CHECK-CHANGE-IN-REC`", "COACTUPC `9701-NO-SUCH-PARA`")
        errors, _ = ca.check(self.tmp)
        self.assertIn("docs/migration/architecture.md: COACTUPC has no paragraph 9701-NO-SUCH-PARA", errors)

    def test_blank_allocation_is_reported(self):
        self.edit(ca.ARCH, "| PRTCATBL | Job `PRTCATBL`", "| PRTCATBL | ")
        self.edit(ca.ARCH, "(unload TCATBALF to `TCATBALF.BKUP(+1)`, SORT report) |", "|")
        errors, _ = ca.check(self.tmp)
        self.assertIn("JCL members: PRTCATBL has an empty cell (no allocation)", errors)

    def test_swapped_transactions_are_reported(self):
        self.edit(ca.ARCH, "| COSGN0A | CC00 |", "| COSGN0A | CM00 |")
        self.edit(ca.ARCH, "| COMEN1A | CM00 |", "| COMEN1A | CC00 |")
        errors, _ = ca.check(self.tmp)
        self.assertIn("CICS transactions: CM00 is paired with 'COSGN00C', inventory says 'COMEN01C'", errors)
        self.assertIn("CICS transactions: CC00 is paired with 'COMEN01C', inventory says 'COSGN00C'", errors)

    def test_unknown_program_in_annotation_is_reported(self):
        rel = ca.ADR_DIR / "0009-traceability-to-cobol-program-and-paragraph.md"
        self.edit(rel, 'program = "CBACT04C"', 'program = "CBACT4C"')
        errors, _ = ca.check(self.tmp)
        self.assertIn(f"{rel}: unknown program CBACT4C (paragraph 1300-COMPUTE-INTEREST)", errors)

    def test_envelope_and_cobol_marker_paragraphs_are_checked(self):
        self.edit(ca.ARCH, '"paragraph": "9700-CHECK-CHANGE-IN-REC"', '"paragraph": "9700-NOPE"')
        self.edit(ca.ARCH, "/** @cobol COSGN00C PROCESS-ENTER-KEY */", "/** @cobol COSGN00C NO-SUCH-KEY */")
        errors, _ = ca.check(self.tmp)
        self.assertIn("docs/migration/architecture.md: COACTUPC has no paragraph 9700-NOPE", errors)
        self.assertIn("docs/migration/architecture.md: COSGN00C has no paragraph NO-SUCH-KEY", errors)

    def test_broken_heading_link_is_reported(self):
        self.edit(ca.ARCH, "[`inventory.md`](inventory.md)", "[`inventory.md`](inventory.md#no-such-heading)")
        errors, _ = ca.check(self.tmp)
        self.assertIn("docs/migration/architecture.md: broken link inventory.md#no-such-heading (no such heading)",
                      errors)

    def test_adr_needs_index_and_sections(self):
        (self.tmp / ca.ADR_DIR / "0099-unlisted.md").write_text("# ADR-0099: Unlisted\n\n## Status\nDraft\n")
        errors, _ = ca.check(self.tmp)
        self.assertIn("docs/adr/README.md: 0099-unlisted.md is not indexed", errors)
        self.assertIn("0099-unlisted.md: missing '## Decision' section", errors)


if __name__ == "__main__":
    unittest.main()
