from __future__ import annotations

import random
from pathlib import Path

from ..codec import encode_signed_zoned_cents, format_alphanumeric
from .sample_loader import FlatDataset


def _make_account_record(
    acct_id: int,
    curr_bal_cents: int,
    credit_limit_cents: int,
    cash_limit_cents: int,
    open_date: str,
    exp_date: str,
    reissue_date: str,
    cyc_credit_cents: int,
    cyc_debit_cents: int,
    zip_code: str,
    group_id: str,
) -> bytes:
    return b"".join(
        (
            f"{acct_id:011d}".encode("ascii"),
            b"Y",
            encode_signed_zoned_cents(curr_bal_cents, 12),
            encode_signed_zoned_cents(credit_limit_cents, 12),
            encode_signed_zoned_cents(cash_limit_cents, 12),
            format_alphanumeric(open_date, 10),
            format_alphanumeric(exp_date, 10),
            format_alphanumeric(reissue_date, 10),
            encode_signed_zoned_cents(cyc_credit_cents, 12),
            encode_signed_zoned_cents(cyc_debit_cents, 12),
            format_alphanumeric(zip_code, 10),
            format_alphanumeric(group_id, 10),
            b" " * 178,
        )
    )


def _make_xref_record(card_num: str, cust_id: int, acct_id: int) -> bytes:
    return b"".join(
        (
            format_alphanumeric(card_num, 16),
            f"{cust_id:09d}".encode("ascii"),
            f"{acct_id:011d}".encode("ascii"),
            b" " * 14,
        )
    )


def _make_tcatbal_record(
    acct_id: int, type_cd: str, cat_cd: int, bal_cents: int, filler: bytes = b"0" * 22
) -> bytes:
    return b"".join(
        (
            f"{acct_id:011d}".encode("ascii"),
            format_alphanumeric(type_cd, 2),
            f"{cat_cd:04d}".encode("ascii"),
            encode_signed_zoned_cents(bal_cents, 11),
            filler,
        )
    )


def _make_dalytran_record(
    tran_id: str,
    type_cd: str,
    cat_cd: int,
    source: str,
    desc: str,
    amt_cents: int,
    merchant_id: int,
    merchant_name: str,
    merchant_city: str,
    merchant_zip: str,
    card_num: str,
    orig_ts: str,
) -> bytes:
    return b"".join(
        (
            format_alphanumeric(tran_id, 16),
            format_alphanumeric(type_cd, 2),
            f"{cat_cd:04d}".encode("ascii"),
            format_alphanumeric(source, 10),
            format_alphanumeric(desc, 100),
            encode_signed_zoned_cents(amt_cents, 11),
            f"{merchant_id:09d}".encode("ascii"),
            format_alphanumeric(merchant_name, 50),
            format_alphanumeric(merchant_city, 50),
            format_alphanumeric(merchant_zip, 10),
            format_alphanumeric(card_num, 16),
            format_alphanumeric(orig_ts, 26),
            b" " * 26,
            b" " * 20,
        )
    )


def generate_synthetic_dataset(
    target_dir: Path,
    *,
    num_transactions: int = 100_000,
    num_accounts: int = 2_000,
    seed: int = 20261217,
) -> FlatDataset:
    """
    Generate a deterministic synthetic dataset covering all CBTRN02C rules and edge cases:
    - Normal purchases (positive amounts) and returns/refunds (negative amounts)
    - Zero-dollar transactions (amt == 0.00 -> cycle credit)
    - Reject 100: unknown card number
    - Reject 101: card mapped to missing account
    - Reject 102: over credit limit (plus exact limit boundary that passes)
    - Reject 103: transaction date after account expiration (plus exact date boundary that passes)
    - Combined 102 + 103 failure on the same record (verifying 103 overwrites 102)
    - Both existing and newly created TCATBALF records
    """
    if num_accounts < 1:
        raise ValueError("num_accounts must be >= 1")
    rng = random.Random(seed)
    target_dir.mkdir(parents=True, exist_ok=True)

    acct_records: list[bytes] = []
    valid_cards: list[str] = []
    expired_cards: list[str] = []
    low_limit_cards: list[str] = []
    expired_and_low_cards: list[str] = []
    boundary_acct_card: str = ""
    orphan_cards: list[str] = []
    xref_records: list[bytes] = []
    tcatbal_records: list[bytes] = []

    for i in range(1, num_accounts + 1):
        # Partition accounts across scenarios
        if i == 1:
            # Dedicated exact-boundary account: limit=1000.00, exp=2025-06-15
            credit_limit = 100_000
            exp_date = "2025-06-15"
            curr_bal = 0
            cyc_cred = 0
            cyc_deb = 0
        elif i <= int(num_accounts * 0.05):
            # Expired accounts with normal limits (exercises 103)
            credit_limit = rng.randint(500_000, 2_000_000)
            exp_date = "2024-12-31"
            curr_bal = rng.randint(0, 100_000)
            cyc_cred = rng.randint(0, 50_000)
            cyc_deb = -rng.randint(0, 10_000)
        elif i <= int(num_accounts * 0.10):
            # Expired AND low-limit accounts (exercises 102+103 precedence -> 103)
            credit_limit = 5_000  # $50.00
            exp_date = "2024-06-30"
            curr_bal = 4_000
            cyc_cred = 4_000
            cyc_deb = 0
        elif i <= int(num_accounts * 0.20):
            # Active low-limit accounts (exercises 102 overlimit)
            credit_limit = rng.randint(10_000, 40_000)
            exp_date = "2028-12-31"
            curr_bal = rng.randint(0, 20_000)
            cyc_cred = rng.randint(0, 15_000)
            cyc_deb = -rng.randint(0, 5_000)
        else:
            # Normal active accounts with generous limits
            credit_limit = rng.randint(5_000_000, 50_000_000)
            exp_date = "2029-12-31"
            curr_bal = rng.randint(-50_000, 500_000)
            cyc_cred = rng.randint(0, 200_000)
            cyc_deb = -rng.randint(0, 50_000)

        acct_records.append(
            _make_account_record(
                acct_id=i,
                curr_bal_cents=curr_bal,
                credit_limit_cents=credit_limit,
                cash_limit_cents=credit_limit // 2,
                open_date="2018-01-15",
                exp_date=exp_date,
                reissue_date=exp_date,
                cyc_credit_cents=cyc_cred,
                cyc_debit_cents=cyc_deb,
                zip_code=f"{10000 + (i % 89999):05d}",
                group_id="A000000000",
            )
        )

        card_num = f"4000{i:012d}"
        xref_records.append(_make_xref_record(card_num, i, i))
        if i == 1:
            boundary_acct_card = card_num
        elif i <= int(num_accounts * 0.05):
            expired_cards.append(card_num)
        elif i <= int(num_accounts * 0.10):
            expired_and_low_cards.append(card_num)
        elif i <= int(num_accounts * 0.20):
            low_limit_cards.append(card_num)
        else:
            valid_cards.append(card_num)

        # Pre-seed TCATBALF for roughly half of accounts on type 01 cat 0001
        if i % 2 == 0:
            tcatbal_records.append(
                _make_tcatbal_record(i, "01", 1, rng.randint(0, 50_000))
            )

    # Add orphan cards whose account IDs do not exist in ACCTFILE (exercises 101)
    num_orphans = max(10, num_accounts // 20)
    for j in range(1, num_orphans + 1):
        orphan_card = f"5999{j:012d}"
        missing_acct_id = 90_000_000_000 + j
        xref_records.append(_make_xref_record(orphan_card, 900_000 + j, missing_acct_id))
        orphan_cards.append(orphan_card)

    # Fall back to boundary_acct_card if num_accounts is too small to populate every pool
    if not valid_cards:
        valid_cards.append(boundary_acct_card)
    if not expired_cards:
        expired_cards.append(boundary_acct_card)
    if not expired_and_low_cards:
        expired_and_low_cards.append(boundary_acct_card)
    if not low_limit_cards:
        low_limit_cards.append(boundary_acct_card)

    # Sort XREF and TCATBAL by key for clean deterministic loading
    xref_records.sort(key=lambda r: r[:16])
    tcatbal_records.sort(key=lambda r: r[:17])

    acct_path = target_dir / "acctdata.dat"
    xref_path = target_dir / "cardxref.dat"
    tcatbal_path = target_dir / "tcatbalf.dat"
    dalytran_path = target_dir / "dalytran.dat"

    acct_path.write_bytes(b"".join(acct_records))
    xref_path.write_bytes(b"".join(xref_records))
    tcatbal_path.write_bytes(b"".join(tcatbal_records))

    sources = ("POS TERM", "ONLINE", "OPERATOR", "BATCH")
    merchants = (
        ("Apex Supply Co", "Arlington", "22201"),
        ("Beacon Logistics", "San Diego", "92101"),
        ("Crestline Hardware", "Austin", "78701"),
        ("Delta Transit", "Denver", "80202"),
        ("Evergreen Market", "Seattle", "98101"),
    )

    tran_chunks: list[bytes] = []
    for seq in range(1, num_transactions + 1):
        tran_id = f"SYN{seq:013d}"
        merch_name, merch_city, merch_zip = merchants[seq % len(merchants)]
        source = sources[seq % len(sources)]

        if seq == 1:
            # Exact credit limit + exact expiration date boundary -> MUST PASS
            card = boundary_acct_card
            type_cd, cat_cd, amt = "01", 1, 100_000
            orig_ts = "2025-06-15 12:00:00.000000"
        elif seq == 2:
            # One cent over credit limit on exact expiration date -> MUST REJECT 102
            card = boundary_acct_card
            type_cd, cat_cd, amt = "01", 1, 1
            orig_ts = "2025-06-15 12:01:00.000000"
        elif seq == 3:
            # Zero-dollar transaction on exact expiration date -> MUST PASS (temp_bal == limit)
            card = boundary_acct_card
            type_cd, cat_cd, amt = "01", 2, 0
            orig_ts = "2025-06-15 12:02:00.000000"
        elif seq == 4:
            # One day after expiration date with valid amount -> MUST REJECT 103
            card = boundary_acct_card
            type_cd, cat_cd, amt = "01", 1, 0
            orig_ts = "2025-06-16 00:00:00.000000"
        elif seq == 5:
            # Both overlimit AND after expiration date -> MUST REJECT 103 (103 overwrites 102)
            card = boundary_acct_card
            type_cd, cat_cd, amt = "01", 1, 50_000
            orig_ts = "2025-06-16 00:05:00.000000"
        else:
            roll = rng.random()
            if roll < 0.02:
                # Reject 100: unknown card
                card = f"9999{rng.randint(1, 999999999999):012d}"
                type_cd, cat_cd, amt = "01", 1, rng.randint(100, 50_000)
                orig_ts = "2025-06-15 09:30:00.000000"
            elif roll < 0.04:
                # Reject 101: orphan card (missing account)
                card = rng.choice(orphan_cards)
                type_cd, cat_cd, amt = "01", 1, rng.randint(100, 50_000)
                orig_ts = "2025-06-15 09:35:00.000000"
            elif roll < 0.07:
                # Reject 103: expired account
                card = rng.choice(expired_cards)
                type_cd, cat_cd, amt = "01", rng.randint(1, 3), rng.randint(100, 10_000)
                orig_ts = "2025-06-15 10:00:00.000000"
            elif roll < 0.09:
                # Combined 102 + 103 -> must yield 103
                card = rng.choice(expired_and_low_cards)
                type_cd, cat_cd, amt = "01", 1, rng.randint(10_000, 50_000)
                orig_ts = "2025-06-15 10:15:00.000000"
            elif roll < 0.15:
                # Active low-limit account (mix of passes and 102 overlimits)
                card = rng.choice(low_limit_cards)
                type_cd, cat_cd, amt = "01", rng.randint(1, 4), rng.randint(500, 35_000)
                orig_ts = "2025-06-15 11:00:00.000000"
            elif roll < 0.30:
                # Negative return/refund transaction on valid active account
                card = rng.choice(valid_cards)
                type_cd, cat_cd = "03", rng.randint(1, 3)
                amt = -rng.randint(100, 25_000)
                orig_ts = "2025-06-15 14:20:00.000000"
            elif roll < 0.31:
                # Zero-dollar transaction
                card = rng.choice(valid_cards)
                type_cd, cat_cd, amt = "01", rng.randint(1, 5), 0
                orig_ts = "2025-06-15 15:00:00.000000"
            else:
                # Normal purchase on valid active account
                card = rng.choice(valid_cards)
                type_cd, cat_cd = "01", rng.randint(1, 5)
                amt = rng.randint(50, 75_000)
                orig_ts = "2025-06-15 16:45:00.000000"

        tran_chunks.append(
            _make_dalytran_record(
                tran_id=tran_id,
                type_cd=type_cd,
                cat_cd=cat_cd,
                source=source,
                desc=f"Synthetic txn {seq} at {merch_name}",
                amt_cents=amt,
                merchant_id=800_000_000 + (seq % 10_000),
                merchant_name=merch_name,
                merchant_city=merch_city,
                merchant_zip=merch_zip,
                card_num=card,
                orig_ts=orig_ts,
            )
        )

    dalytran_path.write_bytes(b"".join(tran_chunks))
    return FlatDataset(
        dalytran=dalytran_path,
        xref=xref_path,
        acct=acct_path,
        tcatbal=tcatbal_path,
    )
