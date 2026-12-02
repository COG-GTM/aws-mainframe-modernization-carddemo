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
        self.assertEqual(summary["programs"], (31, 31))
        self.assertEqual(summary["BMS mapsets"], (17, 17))
        self.assertEqual(summary["JCL members"], (40, 40))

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

    def test_adr_needs_index_and_sections(self):
        (self.tmp / ca.ADR_DIR / "0099-unlisted.md").write_text("# ADR-0099: Unlisted\n\n## Status\nDraft\n")
        errors, _ = ca.check(self.tmp)
        self.assertIn("docs/adr/README.md: 0099-unlisted.md is not indexed", errors)
        self.assertIn("0099-unlisted.md: missing '## Decision' section", errors)


if __name__ == "__main__":
    unittest.main()
