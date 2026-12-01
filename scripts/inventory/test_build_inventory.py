"""Unit tests for the CardDemo inventory generator (plan step s1.1)."""
import os, sys, unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import build_inventory as bi  # noqa: E402
import cobol  # noqa: E402

APP = bi.APP


def src(*p):
    return bi.read(os.path.join(APP, *p))


class CobolLayout(unittest.TestCase):
    def test_pic_sizes(self):
        self.assertEqual(cobol.pic_size("X(10)", None), 10)
        self.assertEqual(cobol.pic_size("S9(10)V99", None), 12)
        self.assertEqual(cobol.pic_size("S9(7)V99", "COMP-3"), 5)
        self.assertEqual(cobol.pic_size("9(9)", "COMP"), 4)
        self.assertEqual(cobol.pic_size("9(4)", "BINARY"), 2)

    def test_account_record_is_300_bytes(self):  # CVACT01Y ACCOUNT-RECORD, ACCTDATA LRECL 300
        rec = cobol.layout(src("cpy", "CVACT01Y.cpy"))[0]
        self.assertEqual((rec["name"], rec["length"]), ("ACCOUNT-RECORD", 300))
        self.assertEqual(rec["fields"][0], {"level": 5, "name": "ACCT-ID", "offset": 0, "length": 11, "pic": "9(11)"})

    def test_redefines_and_occurs(self):  # CVEXPORT: REDEFINES must not grow the record
        rec = cobol.layout(src("cpy", "CVEXPORT.cpy"))[0]
        self.assertEqual(rec["length"], 500)
        seq = next(f for f in rec["fields"] if f["name"] == "EXPORT-SEQUENCE-NUM")
        self.assertEqual((seq["offset"], seq["length"]), (27, 4))

    def test_paragraphs(self):  # COSGN00C MAIN-PARA / PROCESS-ENTER-KEY / READ-USER-SEC-FILE
        paras = cobol.paragraphs(src("cbl", "COSGN00C.cbl"))
        for p in ("MAIN-PARA", "PROCESS-ENTER-KEY", "READ-USER-SEC-FILE"):
            self.assertIn(p, paras)


class Parsers(unittest.TestCase):
    def test_posttran_dd_bindings(self):  # POSTTRAN STEP15 runs CBTRN02C
        j = bi.parse_jcl(os.path.join(APP, "jcl", "POSTTRAN.jcl"), set())
        step = j["steps"][0]
        self.assertEqual((step["step"], step["program"]), ("STEP15", "CBTRN02C"))
        dd = {d["dd"]: d for d in step["dd"]}
        self.assertEqual(dd["TRANFILE"]["dsn"], "AWS.M2.CARDDEMO.TRANSACT.VSAM.KSDS")
        self.assertEqual((dd["DALYREJS"]["dsn"], dd["DALYREJS"]["generation"], dd["DALYREJS"]["disp"]),
                         ("AWS.M2.CARDDEMO.DALYREJS", "+1", "NEW"))

    def test_proc_override_and_symbol(self):  # TRANREPT STEP05R EXEC PROC=REPROC, CNTLLIB symbol
        j = bi.parse_jcl(os.path.join(APP, "jcl", "TRANREPT.jcl"), {"REPROC"})
        self.assertEqual(j["steps"][0].get("proc"), "REPROC")
        self.assertEqual([s.get("program") for s in j["steps"][1:]], ["SORT", "CBTRN03C"])
        p = bi.parse_jcl(os.path.join(APP, "proc", "REPROC.prc"), set())
        sysin = next(d for d in p["steps"][0]["dd"] if d["dd"] == "SYSIN")
        self.assertEqual(sysin.get("member"), "REPROCT")

    def test_sign_on_xctl_targets(self):  # COSGN00C PROCESS-ENTER-KEY -> COADM01C (admin) / COMEN01C (user)
        p = bi.parse_program(os.path.join(APP, "cbl", "COSGN00C.cbl"), {}, {})
        self.assertTrue(p["online"])
        self.assertEqual(sorted(p["xctl"]), ["COADM01C", "COMEN01C"])
        self.assertEqual(p["cics_files"], ["USRSEC"])

    def test_listcat_aix(self):
        lc = bi.parse_listcat(os.path.join(APP, "catlg", "LISTCAT.txt"))
        aix = {e["name"]: e["attrs"] for e in lc if e["kind"] == "AIX"}
        self.assertEqual(aix["AWS.M2.CARDDEMO.CARDXREF.VSAM.AIX"]["AXRKP"], 25)
        self.assertEqual(aix["AWS.M2.CARDDEMO.TRANSACT.VSAM.AIX"]["KEYLEN"], 26)


class Inventory(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.inv = bi.build()

    def test_completeness_checks_pass(self):
        self.assertEqual(bi.check(self.inv), [])

    def test_assembler_callers(self):
        self.assertEqual({a["name"]: a["callers"] for a in self.inv["assembler"]},
                         {"COBDATFT": ["CBACT01C"], "MVSWAIT": ["COBSWAIT"]})

    def test_vsam_keys(self):
        v = {x["dsn"]: x for x in self.inv["datasets"]["vsam"]}
        self.assertEqual(v["AWS.M2.CARDDEMO.ACCTDATA.VSAM.KSDS"]["key_field"], "ACCT-ID")
        self.assertEqual(v["AWS.M2.CARDDEMO.CARDXREF.VSAM.KSDS"]["alternate_indexes"][0]["key_field"], "XREF-ACCT-ID")
        self.assertEqual(v["AWS.M2.CARDDEMO.TRANSACT.VSAM.KSDS"]["alternate_indexes"][0]["key_field"], "TRAN-PROC-TS")

    def test_unknown_system_copybook_fails_check(self):
        import copy
        inv = copy.deepcopy(self.inv)
        inv["programs"][0]["copybooks_system"].append("CVGONE01Y")
        self.assertTrue(any("CVGONE01Y" in e for e in bi.check(inv)))

    def test_jcl_side_dependencies(self):
        edges = {(e["from"], e["to"], e["kind"]) for e in self.inv["edges"]}
        self.assertIn(("job:CLOSEFIL", "dataset:AWS.M2.CARDDEMO.ACCTDATA.VSAM.KSDS", "cics-close"), edges)
        self.assertIn(("job:INTRDRJ1", "job:INTRDRJ2", "submits"), edges)
        self.assertIn(("job:TRANBKP", "dataset:AWS.M2.CARDDEMO.CNTL", "proc-parm"), edges)
        self.assertIn(("job:PRTCATBL", "dataset:AWS.M2.CARDDEMO.PROC", "jcllib"), edges)
        f = [x for x in self.inv["findings"] if x["item"] == "INTRDRJ2"]
        self.assertIn("internal reader", f[0]["detail"])

    def test_job_side_findings_and_refs(self):
        ids = {(x["id"], x["item"]) for x in self.inv["findings"]}
        self.assertIn(("cemt-file-outside-job", "TRANFILE CXACAIX"), ids)
        self.assertIn(("unallocated-dd", "CBIMPORT.STEP01 CARDOUT"), ids)
        v = {x["dsn"]: x for x in self.inv["datasets"]["vsam"]}
        self.assertIn("CLOSEFIL.CLCIFIL.CEMT-CLOSE", v["AWS.M2.CARDDEMO.ACCTDATA.VSAM.KSDS"]["jcl_refs"])
        aix = v["AWS.M2.CARDDEMO.TRANSACT.VSAM.KSDS"]["alternate_indexes"][0]
        self.assertEqual(aix["defined_by"], "TRANFILE, TRANIDX")
        sysin = [d for d in self.inv["procs"][0]["steps"][0]["dd"] if d["dd"] == "SYSIN"][0]
        self.assertEqual((sysin["dsn"], sysin["member"]), ("&CNTLLIB", "REPROCT"))
        p = {x["name"]: x for x in self.inv["programs"]}
        self.assertEqual(p["CORPT00C"]["submit_overrides"], ["STEP05R.SYMNAMES DD *", "STEP10R.DATEPARM DD *"])

    def test_idcams_relate_gdg_limit_tso_and_proc_checks(self):
        import copy
        v = {x["dsn"]: x for x in self.inv["datasets"]["vsam"]}
        refs = v["AWS.M2.CARDDEMO.TRANSACT.VSAM.KSDS"]["jcl_refs"]
        self.assertIn("TRANIDX.STEP20.IDCAMS-RELATE", refs)
        self.assertFalse([r for r in refs if r.startswith("TRANIDX") and "DEFINE" in r])
        ids = {(x["id"], x["item"]) for x in self.inv["findings"]}
        self.assertIn(("gdg-limit-conflict", "AWS.M2.CARDDEMO.TRANREPT"), ids)
        edges = {(e["from"], e["to"], e["kind"]) for e in self.inv["edges"]}
        self.assertIn(("job:TXT2PDF1", "dataset:AWS.M2.CARDDEMO.STATEMNT.PS.PDF", "tso-output"), edges)
        inv = copy.deepcopy(self.inv)
        [j for j in inv["jobs"] if j["name"] == "PRTCATBL"][0]["steps"][-1]["proc"] = "NOPROC"
        self.assertTrue(any("NOPROC" in e for e in bi.check(inv)))
        inv = copy.deepcopy(self.inv)
        [x for x in inv["datasets"]["vsam"] if x["dsn"] == "AWS.M2.CARDDEMO.ACCTDATA.VSAM.KSDS"][0]["key_length"] = 10
        f = bi.findings(inv, set(), set(), {p["name"] for p in inv["programs"]}, {m["name"] for m in inv["maps"]})
        self.assertIn("jcl-listcat-conflict", {x["id"] for x in f})

    def test_pic_repeat_csd_tdq_and_step_program_checks(self):
        import copy
        from cobol import pic_size
        self.assertEqual(pic_size("X(999999999999)", None), 999999999999)
        self.assertEqual(pic_size("S9(7)V99", "COMP-3"), 5)
        self.assertIn({"name": "JOBS", "type": "EXTRA", "ddname": "INREADER"},
                      [{k: q[k] for k in ("name", "type", "ddname")} for q in self.inv["csd"]["tdqueues"]])
        inv = copy.deepcopy(self.inv)
        inv["csd"]["files"][0]["dsn"] = "AWS.M2.CARDDEMO.TYPO.VSAM.KSDS"
        inv["datasets"]["other"].append({"dsn": "AWS.M2.CARDDEMO.TYPO.VSAM.KSDS"})
        self.assertTrue(any("TYPO" in e for e in bi.check(inv)))
        inv = copy.deepcopy(self.inv)
        st = [s for j in inv["jobs"] if j["name"] == "POSTTRAN" for s in j["steps"] if s.get("program") == "CBTRN02C"][0]
        st["program"] = "CBTRN02X"
        self.assertTrue(any("CBTRN02X" in e for e in bi.check(inv)))

    def test_csdup_defines_gdg_members_and_proc_refs(self):
        import copy
        st = [s for j in self.inv["jobs"] if j["name"] == "CBADMCDJ" for s in j["steps"] if s.get("program") == "DFHCSDUP"][0]
        self.assertIn(("PROGRAM", "COSGN00C"), {(c["type"], c["name"]) for c in st["csd_defines"]})
        edges = {(e["from"], e["to"], e["kind"]) for e in self.inv["edges"]}
        self.assertIn(("job:CBADMCDJ", "program:COSGN00C", "csd-define"), edges)
        refs = [r for k in ("other", "gdg", "vsam") for d in self.inv["datasets"][k] for r in d["jcl_refs"] if r.endswith("SORTIN")]
        self.assertIn("TRANREPT.PRC.STEP05R.SORTIN", refs)
        self.assertIn("TRANREPT.STEP05R.SORTIN", refs)
        self.assertIn(("job:FTPJCL", "dataset:AWS.M2.CARDEMO.FTP.TEST", "ftp-input"), edges)
        inv = copy.deepcopy(self.inv)
        dd = [d for j in inv["jobs"] if j["name"] == "COMBTRAN" for s in j["steps"] for d in s["dd"] if d.get("generation") == "0"][0]
        dd["dsn"] = "AWS.M2.CARDDEMO.SYSTRNX"
        self.assertTrue(any("SYSTRNX" in e for e in bi.check(inv)))
        inv = copy.deepcopy(self.inv)
        inv["control_files"] = [c for c in inv["control_files"] if c["name"] != "REPROCT"]
        self.assertTrue(any("REPROCT" in e for e in bi.check(inv)))

    def test_outputs_are_current(self):
        self.assertEqual(bi.read(bi.OUT_JSON).replace("\r\n", "\n"), bi.dump_json(self.inv))
        self.assertEqual(bi.read(bi.OUT_MD).replace("\r\n", "\n"), bi.render_md(self.inv))


if __name__ == "__main__":
    unittest.main()
