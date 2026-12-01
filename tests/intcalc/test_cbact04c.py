"""CBACT04C (INTCALC) behaviour under GnuCOBOL.

Run: python3 -m unittest discover -s tests/intcalc -v
"""
import tempfile
import unittest
from decimal import Decimal
from pathlib import Path

from run import run

POSITIVE = "{ABCDEFGHI"
NEGATIVE = "}JKLMNOPQR"
GROUP = "A000000000"
RATES = {("01", 1): Decimal("15.00"), ("01", 2): Decimal("25.00")}


def zoned(value: Decimal, digits: int) -> str:
    """Signed zoned decimal, EBCDIC sign convention (-fsign=EBCDIC), 2 implied decimals."""
    text = f"{abs(int(value * 100)):0{digits}d}"
    sign = NEGATIVE if value < 0 else POSITIVE
    return text[:-1] + sign[int(text[-1])]


def unzoned(text: str) -> Decimal:
    last = text[-1]
    sign, digit = (-1, NEGATIVE.index(last)) if last in NEGATIVE else (1, POSITIVE.index(last))
    return sign * Decimal(int(text[:-1] + str(digit))) / 100


def account(acct_id, bal, cyc_credit, cyc_debit):
    rec = (f"{acct_id:011d}Y" + zoned(bal, 12) + zoned(Decimal("5000"), 12) + zoned(Decimal("1000"), 12)
           + "2020-01-012030-01-012030-01-01" + zoned(cyc_credit, 12) + zoned(cyc_debit, 12)
           + "12345     " + GROUP)
    return rec.ljust(300)


def parse_accounts(data: bytes):
    recs = [data[i:i + 300].decode() for i in range(0, len(data), 300)]
    return {int(r[0:11]): (unzoned(r[12:24]), unzoned(r[78:90]), unzoned(r[90:102])) for r in recs}


class LastAccountTest(unittest.TestCase):
    # acct id -> (curr bal, cycle credit, cycle debit); the last account has two category balances
    ACCOUNTS = {
        1: (Decimal("100.00"), Decimal("10.00"), Decimal("20.00")),
        2: (Decimal("200.00"), Decimal("30.00"), Decimal("40.00")),
        3: (Decimal("300.00"), Decimal("50.00"), Decimal("60.00")),
    }
    # (acct id, type, category, balance)
    TCATBAL = [
        (1, "01", 1, Decimal("1200.00")),
        (2, "01", 2, Decimal("2400.00")),
        (3, "01", 1, Decimal("1200.00")),
        (3, "01", 2, Decimal("2400.00")),
    ]

    def run_intcalc(self, tcatbal):
        workdir = tempfile.TemporaryDirectory()
        self.addCleanup(workdir.cleanup)
        tmp = Path(workdir.name)
        (tmp / "acctdata.txt").write_text(
            "".join(account(a, *v) + "\n" for a, v in self.ACCOUNTS.items()))
        (tmp / "cardxref.txt").write_text(
            "".join(f"{4000000000000000 + a:016d}{a:09d}{a:011d}".ljust(50) + "\n" for a in self.ACCOUNTS))
        (tmp / "discgrp.txt").write_text(
            "".join(f"{GROUP}{t}{c:04d}{zoned(r, 6)}".ljust(50) + "\n" for (t, c), r in RATES.items()))
        (tmp / "tcatbal.txt").write_text(
            "".join(f"{a:011d}{t}{c:04d}{zoned(b, 11)}".ljust(50) + "\n" for a, t, c, b in tcatbal))
        out = tmp / "out"
        rc = run(tmp, out)
        return rc, parse_accounts((out / "ACCTDATA").read_bytes()), (out / "SYSTRAN").stat().st_size // 350

    def test_every_account_in_tcatbalf_is_updated_including_the_last(self):
        rc, after, systran = self.run_intcalc(self.TCATBAL)
        self.assertEqual(rc, 0)
        self.assertEqual(systran, len(self.TCATBAL))
        for acct_id, (bal, _, _) in self.ACCOUNTS.items():
            interest = sum((b * RATES[(t, c)] / 1200).quantize(Decimal("0.01"))
                           for a, t, c, b in self.TCATBAL if a == acct_id)
            with self.subTest(account=acct_id):
                self.assertEqual(after[acct_id], (bal + interest, Decimal("0.00"), Decimal("0.00")))

    def test_empty_tcatbalf_leaves_accounts_unchanged(self):
        rc, after, systran = self.run_intcalc([])
        self.assertEqual(rc, 0)
        self.assertEqual(systran, 0)
        self.assertEqual(after, self.ACCOUNTS)


if __name__ == "__main__":
    unittest.main()
