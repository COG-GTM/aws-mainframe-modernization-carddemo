"""Unit tests for the business-rules generator and checker (plan step s1.3)."""
import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import build_rules as br  # noqa: E402
import source_facts as sf  # noqa: E402


def prog(name):
    path = dict(sf.programs())[name]
    return sf.Program(name, path)


class Scope(unittest.TestCase):
    def test_all_31_programs_have_a_rules_file(self):
        names = [n for n, _ in sf.programs()]
        self.assertEqual(len(names), 31)
        for n in names:
            self.assertTrue(os.path.isfile(os.path.join(br.OUT, f"{n}.md")), n)

    def test_baseline_is_current_and_valid(self):
        self.assertEqual(br.build(check=True), [])


class ProcedureCopybooks(unittest.TestCase):
    def setUp(self):
        self.books = br.procedure_copybooks([prog(n) for n, _ in sf.programs()])

    def test_paragraph_copybooks_are_discovered(self):
        self.assertEqual(sorted(self.books), ["CSSTRPFY", "CSUTLDPY"])
        self.assertIn("COACTUPC", [p for p, _ in self.books["CSUTLDPY"][1]])
        names = [n for n, _, _ in self.books["CSUTLDPY"][0].paragraphs]
        self.assertIn("EDIT-DATE-OF-BIRTH", names)

    def test_copybook_paragraph_needs_a_row(self):
        book = self.books["CSUTLDPY"][0]
        doc = br.split(br.read(os.path.join(br.OUT, "CSUTLDPY.md")))
        self.assertEqual(br.check_curated(book, doc), [])
        lines = [l for l in doc.splitlines() if not l.startswith("| EDIT-DATE-OF-BIRTH ")]
        self.assertIn("CSUTLDPY: paragraph EDIT-DATE-OF-BIRTH has no row in a Paragraph table",
                      br.check_curated(book, "\n".join(lines)))


class EntryAndSpacing(unittest.TestCase):
    def test_entry_only_program_needs_entry_row(self):
        doc = br.split(br.read(os.path.join(br.OUT, "COBSWAIT.md")))
        self.assertEqual(br.check_curated(prog("COBSWAIT"), doc), [])
        lines = [l for l in doc.splitlines() if not l.startswith("| (entry) ")]
        self.assertIn("COBSWAIT: paragraph (entry) has no row in a Paragraph table",
                      br.check_curated(prog("COBSWAIT"), "\n".join(lines)))

    def test_inner_spacing_of_messages_is_exact(self):
        doc = br.split(br.read(os.path.join(br.OUT, "COACTVWC.md")))
        bad = doc.replace("`Account Filter must  be", "`Account Filter must be")
        self.assertTrue(any("is not a literal" in e for e in br.check_curated(prog("COACTVWC"), bad)))


class SourceFacts(unittest.TestCase):
    def test_paragraphs_have_source_ranges(self):
        p = prog("COUSR03C")
        names = [n for n, _, _ in p.paragraphs]
        self.assertIn("DELETE-USER-SEC-FILE", names)
        self.assertIn("READ-USER-SEC-FILE", names)
        for _, s, e in p.paragraphs:
            self.assertTrue(1 <= s <= e <= p.n)

    def test_read_update_and_rewrite_are_extracted(self):
        md = sf.render(sf.extract(prog("COACTUPC")))
        self.assertIn("UPDATE", md)
        self.assertIn("REWRITE", md)

    def test_literals_include_copybook_messages(self):
        lits = br.literals(prog("COUSR01C"))
        self.assertIn("First Name can NOT be empty...", lits)
        self.assertTrue(any("Invalid key pressed" in s for s in lits))  # CSMSG01Y

    def test_fd_record_from_copybook_maps_to_file(self):
        io = sf.render(sf.extract(prog("CBIMPORT")))
        self.assertIn("| WRITE | CUSTOMER-OUTPUT |", io)

    def test_bms_map_is_parsed(self):
        md = sf.render(sf.extract(prog("COSGN00C")))
        self.assertIn("USERID", md)
        self.assertIn("PASSWD", md)


class Checker(unittest.TestCase):
    def setUp(self):
        self.p = prog("COUSR03C")
        doc = br.read(os.path.join(br.OUT, "COUSR03C.md"))
        self.curated = br.split(doc)

    def test_curated_doc_passes(self):
        self.assertEqual(br.check_curated(self.p, self.curated), [])

    def test_stub_is_rejected(self):
        self.assertEqual(br.check_curated(self.p, br.stub("COUSR03C")),
                         ["COUSR03C: curated business rules missing"])

    def test_missing_paragraph_is_reported(self):
        bad = self.curated.replace("DELETE-USER-SEC-FILE", "X")
        self.assertIn("COUSR03C: paragraph DELETE-USER-SEC-FILE has no row in a Paragraph table",
                      br.check_curated(self.p, bad))

    def test_out_of_range_citation_is_reported(self):
        errs = br.check_curated(self.p, self.curated + "\nSee L99999.\n")
        self.assertTrue(any("citation L99999 outside" in e for e in errs), errs)

    def test_bad_file_citation_is_reported(self):
        errs = br.check_curated(self.p, self.curated + "\nSee app/cpy/CSMSG01Y.cpy:9999.\n")
        self.assertTrue(any("outside" in e for e in errs), errs)

    def test_file_citation_outside_checkout_is_rejected(self):
        errs = br.check_curated(self.p, self.curated + "\nSee app/../../etc/passwd:1.\n")
        self.assertTrue(any("outside the checkout" in e for e in errs))
        self.assertFalse(any("outside 1-" in e for e in errs))

    def test_invented_message_is_reported(self):
        bad = self.curated + ("\n| Paragraph | Rule | Message | Source |\n|---|---|---|---|\n"
                              "| MAIN-PARA | x | `This text is not in the source` | "
                              f"L{dict((n, s) for n, s, _ in self.p.paragraphs)['MAIN-PARA']} |\n")
        errs = br.check_curated(self.p, bad)
        self.assertIn("COUSR03C: message `This text is not in the source` is not a literal in the source", errs)

    def test_mention_outside_a_paragraph_row_is_not_coverage(self):
        lines = [l for l in self.curated.splitlines() if not l.startswith("| DELETE-USER-SEC-FILE ")]
        bad = "\n".join(lines) + "\nDELETE-USER-SEC-FILE is mentioned in prose only.\n"
        self.assertIn("COUSR03C: paragraph DELETE-USER-SEC-FILE has no row in a Paragraph table",
                      br.check_curated(self.p, bad))

    def test_truncated_message_is_reported(self):
        bad = self.curated.replace("`Press PF5 key to delete this user ...`", "`Press PF5 key`")
        self.assertNotEqual(bad, self.curated)
        self.assertIn("COUSR03C: message `Press PF5 key` is not a literal in the source",
                      br.check_curated(self.p, bad))

    def test_row_citing_outside_its_paragraph_is_reported(self):
        bad = self.curated + "\n| Paragraph | Rule | Source |\n|---|---|---|\n| MAIN-PARA | x | L1 |\n"
        errs = br.check_curated(self.p, bad)
        self.assertTrue(any("row MAIN-PARA cites no line inside MAIN-PARA" in e for e in errs), errs)


if __name__ == "__main__":
    unittest.main()
