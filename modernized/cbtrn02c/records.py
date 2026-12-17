from __future__ import annotations

from dataclasses import dataclass

from .codec import (
    decode_signed_zoned_cents,
    encode_signed_zoned_cents,
    format_alphanumeric,
    format_unsigned_int,
)

DALYTRAN_RECLEN = 350
TRAN_RECLEN = 350
XREF_RECLEN = 50
ACCT_RECLEN = 300
TCATBAL_RECLEN = 50
REJECT_RECLEN = 430


@dataclass
class DailyTranRecord:
    """CVTRA06Y.cpy (RECLN = 350)."""

    tran_id: bytes          # 0:16   PIC X(16)
    type_cd: bytes          # 16:18  PIC X(02)
    cat_cd: bytes           # 18:22  PIC 9(04)
    source: bytes           # 22:32  PIC X(10)
    desc: bytes             # 32:132 PIC X(100)
    amt_raw: bytes          # 132:143 PIC S9(09)V99 (decoded lazily after card/account lookup)
    merchant_id: bytes      # 143:152 PIC 9(09)
    merchant_name: bytes    # 152:202 PIC X(50)
    merchant_city: bytes    # 202:252 PIC X(50)
    merchant_zip: bytes     # 252:262 PIC X(10)
    card_num: bytes         # 262:278 PIC X(16)
    orig_ts: bytes          # 278:304 PIC X(26)
    proc_ts: bytes          # 304:330 PIC X(26)
    filler: bytes           # 330:350 PIC X(20)
    raw: bytes              # exact 350-byte source record for DALYREJS parity
    _amt_cents: int | None = None

    @property
    def amt_cents(self) -> int:
        if self._amt_cents is None:
            self._amt_cents = decode_signed_zoned_cents(self.amt_raw)
        return self._amt_cents

    @classmethod
    def from_bytes(cls, data: bytes) -> DailyTranRecord:
        if len(data) != DALYTRAN_RECLEN:
            raise ValueError(f"Expected {DALYTRAN_RECLEN} bytes, got {len(data)}")
        return cls(
            tran_id=data[0:16],
            type_cd=data[16:18],
            cat_cd=data[18:22],
            source=data[22:32],
            desc=data[32:132],
            amt_raw=data[132:143],
            merchant_id=data[143:152],
            merchant_name=data[152:202],
            merchant_city=data[202:252],
            merchant_zip=data[252:262],
            card_num=data[262:278],
            orig_ts=data[278:304],
            proc_ts=data[304:330],
            filler=data[330:350],
            raw=data,
        )

    def to_tran_bytes(self, proc_ts: bytes) -> bytes:
        """Build CVTRA05Y.cpy TRAN-RECORD (350 bytes) matching 2000-POST-TRANSACTION."""
        return b"".join(
            (
                self.tran_id,
                self.type_cd,
                self.cat_cd,
                self.source,
                self.desc,
                encode_signed_zoned_cents(self.amt_cents, 11),
                self.merchant_id,
                self.merchant_name,
                self.merchant_city,
                self.merchant_zip,
                self.card_num,
                self.orig_ts,
                format_alphanumeric(proc_ts, 26),
                b" " * 20,
            )
        )


@dataclass
class CardXrefRecord:
    """CVACT03Y.cpy (RECLN = 50)."""

    card_num: bytes         # 0:16  PIC X(16)
    cust_id: bytes          # 16:25 PIC 9(09)
    acct_id: bytes          # 25:36 PIC 9(11)
    filler: bytes           # 36:50 PIC X(14)

    @classmethod
    def from_bytes(cls, data: bytes) -> CardXrefRecord:
        if len(data) != XREF_RECLEN:
            raise ValueError(f"Expected {XREF_RECLEN} bytes, got {len(data)}")
        return cls(
            card_num=data[0:16],
            cust_id=data[16:25],
            acct_id=data[25:36],
            filler=data[36:50],
        )


@dataclass
class AccountRecord:
    """CVACT01Y.cpy (RECLN = 300)."""

    acct_id: bytes              # 0:11    PIC 9(11)
    active_status: bytes        # 11:12   PIC X(01)
    curr_bal_cents: int         # 12:24   PIC S9(10)V99
    credit_limit_cents: int     # 24:36   PIC S9(10)V99
    credit_limit_raw: bytes     # 24:36   original bytes preserved on rewrite
    cash_credit_limit_raw: bytes  # 36:48 PIC S9(10)V99 (untouched by CBTRN02C)
    open_date: bytes            # 48:58   PIC X(10)
    expiration_date: bytes      # 58:68   PIC X(10)
    reissue_date: bytes         # 68:78   PIC X(10)
    curr_cyc_credit_cents: int  # 78:90   PIC S9(10)V99
    curr_cyc_debit_cents: int   # 90:102  PIC S9(10)V99
    addr_zip: bytes             # 102:112 PIC X(10)
    group_id: bytes             # 112:122 PIC X(10)
    filler: bytes               # 122:300 PIC X(178)
    raw: bytes                  # original bytes preserved if record is never rewritten

    @classmethod
    def from_bytes(cls, data: bytes) -> AccountRecord:
        if len(data) != ACCT_RECLEN:
            raise ValueError(f"Expected {ACCT_RECLEN} bytes, got {len(data)}")
        return cls(
            acct_id=data[0:11],
            active_status=data[11:12],
            curr_bal_cents=decode_signed_zoned_cents(data[12:24]),
            credit_limit_cents=decode_signed_zoned_cents(data[24:36]),
            credit_limit_raw=data[24:36],
            cash_credit_limit_raw=data[36:48],
            open_date=data[48:58],
            expiration_date=data[58:68],
            reissue_date=data[68:78],
            curr_cyc_credit_cents=decode_signed_zoned_cents(data[78:90]),
            curr_cyc_debit_cents=decode_signed_zoned_cents(data[90:102]),
            addr_zip=data[102:112],
            group_id=data[112:122],
            filler=data[122:300],
            raw=data,
        )

    def to_bytes(self) -> bytes:
        return b"".join(
            (
                self.acct_id,
                self.active_status,
                encode_signed_zoned_cents(self.curr_bal_cents, 12),
                self.credit_limit_raw,
                self.cash_credit_limit_raw,
                self.open_date,
                self.expiration_date,
                self.reissue_date,
                encode_signed_zoned_cents(self.curr_cyc_credit_cents, 12),
                encode_signed_zoned_cents(self.curr_cyc_debit_cents, 12),
                self.addr_zip,
                self.group_id,
                self.filler,
            )
        )


@dataclass
class TranCatBalRecord:
    """CVTRA01Y.cpy (RECLN = 50)."""

    acct_id: bytes          # 0:11  PIC 9(11)
    type_cd: bytes          # 11:13 PIC X(02)
    cat_cd: bytes           # 13:17 PIC 9(04)
    bal_cents: int          # 17:28 PIC S9(09)V99
    filler: bytes           # 28:50 PIC X(22)
    raw: bytes | None = None  # original bytes preserved if record is never rewritten

    @property
    def key(self) -> bytes:
        return self.acct_id + self.type_cd + self.cat_cd

    @classmethod
    def from_bytes(cls, data: bytes) -> TranCatBalRecord:
        if len(data) != TCATBAL_RECLEN:
            raise ValueError(f"Expected {TCATBAL_RECLEN} bytes, got {len(data)}")
        return cls(
            acct_id=data[0:11],
            type_cd=data[11:13],
            cat_cd=data[13:17],
            bal_cents=decode_signed_zoned_cents(data[17:28]),
            filler=data[28:50],
            raw=data,
        )

    def to_bytes(self) -> bytes:
        return b"".join(
            (
                self.acct_id,
                self.type_cd,
                self.cat_cd,
                encode_signed_zoned_cents(self.bal_cents, 11),
                self.filler,
            )
        )


def build_reject_record(dalytran_raw: bytes, reason_code: int, reason_desc: str) -> bytes:
    """Build 430-byte DALYREJS record matching CBTRN02C 2500-WRITE-REJECT-REC."""
    if len(dalytran_raw) != DALYTRAN_RECLEN:
        raise ValueError(f"Expected {DALYTRAN_RECLEN} bytes, got {len(dalytran_raw)}")
    return (
        dalytran_raw
        + format_unsigned_int(reason_code, 4)
        + format_alphanumeric(reason_desc, 76)
    )
