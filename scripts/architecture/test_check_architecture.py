import shutil
import tempfile
import time
import unittest
from pathlib import Path

import check_architecture as ca


class CheckArchitectureTest(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp())
        for rel in (ca.ARCH, ca.INVENTORY):
            (self.tmp / rel).parent.mkdir(parents=True, exist_ok=True)
            shutil.copy(ca.ROOT / rel, self.tmp / rel)
        # The whole checkout, so every link from the docs resolves in the copy too.
        shutil.copytree(ca.ROOT, self.tmp, dirs_exist_ok=True, symlinks=True,
                        ignore=shutil.ignore_patterns(".git", "__pycache__", "node_modules"))
        # Drop symlinks from the fixture so test writes can never leave the temporary tree.
        for path in list(self.tmp.rglob("*")):
            if path.is_symlink():
                path.unlink()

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

    def write(self, rel, text):
        path = self.tmp / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)

    def test_web_proxy_without_internal_routes_passes(self):
        self.write("modernization/frontend/nginx.conf.template",
                   "server {\n  location /api/v1/auth/ { proxy_pass http://auth-service:8081; }\n"
                   "  location / { try_files $uri /index.html; }\n}\n")
        errors, summary = ca.check(self.tmp)
        self.assertEqual(errors, [])
        self.assertEqual(summary["web proxy configs"], (1, 1))

    def test_nginx_proxying_internal_routes_is_reported(self):
        self.write("modernization/frontend/nginx.conf",
                   "server {\n  location /internal/v1/ { proxy_pass http://account-service:8082; }\n}\n")
        errors, _ = ca.check(self.tmp)
        self.assertEqual(errors, ["modernization/frontend/nginx.conf:2: web must never proxy internal routes "
                                  "(ADR-0008 / architecture §10)"])

    def test_vite_proxy_of_internal_routes_is_reported(self):
        self.write("modernization/frontend/vite.config.ts",
                   "export default { server: { proxy: { '/internal': 'http://localhost:8082' } } }\n")
        errors, _ = ca.check(self.tmp)
        self.assertEqual(len(errors), 1)
        self.assertIn("vite.config.ts:1: web must never proxy internal routes", errors[0])

    def test_catch_all_proxy_is_reported(self):
        self.write("modernization/frontend/nginx.conf",
                   "server {\n  location / {\n    proxy_pass http://gateway;\n  }\n}\n")
        errors, _ = ca.check(self.tmp)
        self.assertEqual(errors, ["modernization/frontend/nginx.conf: catch-all 'location /' proxies everything, "
                                  "/internal/v1/** included"])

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

    def test_grouped_and_wrapped_paragraphs_are_checked(self):
        self.edit(ca.ARCH, "`2800-UPDATE-ACCOUNT-REC`, `2900-WRITE-TRANSACTION-FILE`",
                  "`2800-UPDATE-ACCOUNT-REC`, `2901-NOPE`")
        rel = ca.ADR_DIR / "0006-optimistic-locking-for-read-update-rewrite.md"
        self.edit(rel, "COCRDUPC `9300-CHECK-CHANGE-IN-REC`", "COCRDUPC\n`9301-NOPE`")
        errors, _ = ca.check(self.tmp)
        self.assertIn("docs/migration/architecture.md: CBTRN02C has no paragraph 2901-NOPE", errors)
        self.assertIn(f"{rel}: COCRDUPC has no paragraph 9301-NOPE", errors)

    def test_wrong_bms_map_is_reported(self):
        self.edit(ca.ARCH, "| COSGN00 | COSGN0A |", "| COSGN00 | COMEN1A |")
        errors, _ = ca.check(self.tmp)
        self.assertIn("BMS mapsets: COSGN00 is paired with 'COMEN1A', inventory says 'COSGN0A'", errors)

    def test_repeated_heading_anchor_is_accepted(self):
        (self.tmp / "docs/migration/dup.md").write_text("# A\n## Notes\n## Notes\n")
        self.edit(ca.ARCH, "[`inventory.md`](inventory.md)", "[`inventory.md`](inventory.md) [d](dup.md#notes-1)")
        errors, _ = ca.check(self.tmp)
        self.assertEqual(errors, [])

    def test_link_outside_repository_is_reported(self):
        self.edit(ca.ARCH, "[`inventory.md`](inventory.md)", "[`inventory.md`](../../../../etc/passwd)")
        errors, _ = ca.check(self.tmp)
        self.assertIn("docs/migration/architecture.md: link ../../../../etc/passwd points outside the repository",
                      errors)

    def test_prose_link_is_not_an_index_entry(self):
        rel = ca.ADR_DIR / "README.md"
        self.edit(rel, "| [0013](0013-verification-golden-set-and-flow-tests.md) |", "| 0013 |")
        path = self.tmp / rel
        path.write_text(path.read_text() + "\nSee [0013](0013-verification-golden-set-and-flow-tests.md).\n")
        errors, _ = ca.check(self.tmp)
        self.assertIn("docs/adr/README.md: 0013-verification-golden-set-and-flow-tests.md is not indexed", errors)

    def test_paragraph_group_does_not_cross_blank_line(self):
        path = self.tmp / ca.ARCH
        path.write_text(path.read_text() + "\nSee COSGN00C `PROCESS-ENTER-KEY`\n\n`CHANGED` is a code.\n")
        errors, _ = ca.check(self.tmp)
        self.assertEqual(errors, [])

    def test_serial_comma_group_checks_last_paragraph(self):
        path = self.tmp / ca.ARCH
        path.write_text(path.read_text() + "\nCOSGN00C `MAIN-PARA`, `PROCESS-ENTER-KEY`, and `NO-SUCH-PARA`.\n")
        errors, _ = ca.check(self.tmp)
        self.assertIn("docs/migration/architecture.md: COSGN00C has no paragraph NO-SUCH-PARA", errors)

    def test_shortened_program_name_is_reported(self):
        path = self.tmp / ca.ARCH
        path.write_text(path.read_text() + "\nSee COSGN0C `PROCESS-ENTER-KEY`.\n")
        errors, _ = ca.check(self.tmp)
        self.assertIn("docs/migration/architecture.md: unknown program COSGN0C (paragraph PROCESS-ENTER-KEY)", errors)

    def test_pathological_input_is_fast(self):
        path = self.tmp / ca.ARCH
        path.write_text(path.read_text() + "\n" + "](" * 20000 + "\nCOSGN00C" + " " * 20000 + "x\n")
        start = time.monotonic()
        ca.check(self.tmp)
        self.assertLess(time.monotonic() - start, 5)

    def test_backticked_program_reference_is_checked(self):
        path = self.tmp / ca.ARCH
        path.write_text(path.read_text() + "\nSee `COSGN00C` `NO-SUCH-PARA`.\n")
        errors, _ = ca.check(self.tmp)
        self.assertIn("docs/migration/architecture.md: COSGN00C has no paragraph NO-SUCH-PARA", errors)

    def test_backticked_citation_list_switches_program(self):
        path = self.tmp / ca.ARCH
        path.write_text(path.read_text() + "\nSee `COSGN00C` `PROCESS-ENTER-KEY`, `COUSR02C` `UPDATE-USER-INFO`.\n")
        errors, _ = ca.check(self.tmp)
        self.assertEqual([], errors)

    def test_program_without_paragraph_is_reported(self):
        path = self.tmp / ca.ARCH
        path.write_text(path.read_text() + "\nSee `COSGN00C` `PROCESS-ENTER-KEY`, `COUSR02C`.\nAnd `COSGN00C` `COUSR02C`.\n")
        errors, _ = ca.check(self.tmp)
        self.assertIn("docs/migration/architecture.md: COUSR02C is cited without a paragraph", errors)
        self.assertIn("docs/migration/architecture.md: COSGN00C has no paragraph COUSR02C", errors)

    def test_program_shortened_to_a_mapset_is_reported(self):
        path = self.tmp / ca.ARCH
        path.write_text(path.read_text() + "\nSee COSGN00 `PROCESS-ENTER-KEY`.\n")
        errors, _ = ca.check(self.tmp)
        self.assertIn("docs/migration/architecture.md: unknown program COSGN00 (paragraph PROCESS-ENTER-KEY)", errors)

    def test_mapset_followed_by_program_citation(self):
        path = self.tmp / ca.ARCH
        path.write_text(path.read_text() + "\nSee COSGN00 `COSGN0A`, `COSGN00C` `PROCESS-ENTER-KEY`.\n"
                        "And COSGN00 `COSGN0A`, `COSGN00C` `NO-SUCH-PARA`.\n")
        errors, _ = ca.check(self.tmp)
        self.assertNotIn("docs/migration/architecture.md: unknown program COSGN00 (paragraph COSGN0A)", errors)
        self.assertIn("docs/migration/architecture.md: COSGN00C has no paragraph NO-SUCH-PARA", errors)

    def test_header_without_allocation_column_is_reported(self):
        path = self.tmp / ca.ARCH
        text = path.read_text().replace("| JCL member | Disposition |\n|---|---|", "| JCL member |\n|---|", 1)
        path.write_text(text)
        errors, _ = ca.check(self.tmp)
        self.assertIn("JCL members: table in section '11.1' has 1 columns, needs 2", errors)

    def test_removed_allocation_column_is_reported(self):
        path = self.tmp / ca.ARCH
        lines = path.read_text().split("\n")
        start = lines.index("| JCL member | Disposition |")
        i = start
        while lines[i].startswith("|"):
            lines[i] = lines[i].rsplit("|", 2)[0] + "|"
            i += 1
        path.write_text("\n".join(lines))
        errors, _ = ca.check(self.tmp)
        self.assertIn("JCL members: table in section '11.1' has 1 columns, needs 2", errors)

    def test_truncated_row_is_reported(self):
        self.edit(ca.ARCH, "| CBTRN01C | batch | batch-service | Job `CBTRN01C` (CLI only; no JCL on main) |",
                  "| CBTRN01C | batch |")
        errors, _ = ca.check(self.tmp)
        self.assertIn("programs: CBTRN01C has an empty cell (no allocation)", errors)

    def test_symlinked_adr_is_reported(self):
        (self.tmp / ca.ADR_DIR / "0099-link.md").symlink_to(self.tmp / ca.ADR_DIR / "README.md")
        errors, _ = ca.check(self.tmp)
        self.assertIn("docs/adr/0099-link.md: must be a regular file in the repository (no symlinks)", errors)

    def test_adr_needs_index_and_sections(self):
        (self.tmp / ca.ADR_DIR / "0099-unlisted.md").write_text("# ADR-0099: Unlisted\n\n## Status\nDraft\n")
        errors, _ = ca.check(self.tmp)
        self.assertIn("docs/adr/README.md: 0099-unlisted.md is not indexed", errors)
        self.assertIn("0099-unlisted.md: missing '## Decision' section", errors)


if __name__ == "__main__":
    unittest.main()
