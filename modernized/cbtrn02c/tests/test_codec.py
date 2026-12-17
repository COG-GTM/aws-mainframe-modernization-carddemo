from decimal import Decimal

import pytest

from modernized.cbtrn02c.codec import (
    decode_signed_zoned,
    decode_signed_zoned_cents,
    encode_signed_zoned,
    encode_signed_zoned_cents,
    truncate_signed_cents,
)


@pytest.mark.parametrize(
    ("raw", "expected_cents"),
    [
        (b"0000000000{", 0),
        (b"0000000000}", 0),
        (b"0000005047G", 50477),
        (b"0000009190}", -91900),
        (b"0000000707P", -7077),
        (b"00000001940{", 19400),
        (b"00000000001A", 11),
        (b"00000000001J", -11),
        (b"00000000009I", 99),
        (b"00000000009R", -99),
    ],
)
def test_decode_signed_zoned_cents(raw: bytes, expected_cents: int) -> None:
    assert decode_signed_zoned_cents(raw) == expected_cents


@pytest.mark.parametrize(
    ("cents", "digits", "expected"),
    [
        (0, 11, b"0000000000{"),
        (50477, 11, b"0000005047G"),
        (-91900, 11, b"0000009190}"),
        (-7077, 11, b"0000000707P"),
        (19400, 12, b"00000001940{"),
        (-1, 11, b"0000000000J"),
        (1, 11, b"0000000000A"),
    ],
)
def test_encode_signed_zoned_cents(cents: int, digits: int, expected: bytes) -> None:
    assert encode_signed_zoned_cents(cents, digits) == expected


def test_decimal_round_trip() -> None:
    for val in (Decimal("0.00"), Decimal("1234.56"), Decimal("-98765.43"), Decimal("-0.01")):
        encoded = encode_signed_zoned(val, 11)
        assert decode_signed_zoned(encoded) == val


def test_cobol_fixed_width_truncation() -> None:
    # PIC S9(09)V99 holds 11 total digits (max 999,999,999.99)
    assert truncate_signed_cents(100_000_000_005, 11) == 5
    assert truncate_signed_cents(-100_000_000_005, 11) == -5
    assert truncate_signed_cents(100_000_000_000, 11) == 0
