from __future__ import annotations

from decimal import Decimal

# IBM EBCDIC-style signed zoned-decimal overpunch mapping (COBOL -fsign=EBCDIC).
# Positive digits 0..9 map to '{', 'A'..'I'; negative digits 0..9 map to '}', 'J'..'R'.
_POS_OVERPUNCH: dict[int, str] = {
    0: "{",
    1: "A",
    2: "B",
    3: "C",
    4: "D",
    5: "E",
    6: "F",
    7: "G",
    8: "H",
    9: "I",
}
_NEG_OVERPUNCH: dict[int, str] = {
    0: "}",
    1: "J",
    2: "K",
    3: "L",
    4: "M",
    5: "N",
    6: "O",
    7: "P",
    8: "Q",
    9: "R",
}

_DECODE_OVERPUNCH: dict[str, tuple[int, int]] = {}
for _d, _ch in _POS_OVERPUNCH.items():
    _DECODE_OVERPUNCH[_ch] = (_d, 1)
for _d, _ch in _NEG_OVERPUNCH.items():
    _DECODE_OVERPUNCH[_ch] = (_d, -1)
for _d in range(10):
    _DECODE_OVERPUNCH[str(_d)] = (_d, 1)

_CENT = Decimal("0.01")


def decode_signed_zoned_cents(raw: bytes) -> int:
    """Decode an IBM signed zoned-decimal field (V99) into signed integer cents."""
    text = raw.decode("ascii")
    if not text:
        raise ValueError("Empty zoned-decimal field")
    last = text[-1]
    if last not in _DECODE_OVERPUNCH:
        raise ValueError(f"Invalid overpunch character {last!r} in {text!r}")
    last_digit, sign = _DECODE_OVERPUNCH[last]
    prefix = text[:-1]
    if prefix and not prefix.isdigit():
        raise ValueError(f"Non-numeric prefix in zoned-decimal field {text!r}")
    magnitude = (int(prefix) * 10 + last_digit) if prefix else last_digit
    return sign * magnitude


def truncate_signed_cents(cents: int, total_digits: int) -> int:
    """Apply COBOL PIC S9(N)V99 fixed-width truncation (no ON SIZE ERROR)."""
    modulus = 10 ** total_digits
    magnitude = abs(cents) % modulus
    if magnitude == 0:
        return 0
    return -magnitude if cents < 0 else magnitude


def encode_signed_zoned_cents(cents: int, total_digits: int) -> bytes:
    """Encode signed integer cents into IBM EBCDIC-overpunch zoned decimal bytes."""
    truncated = truncate_signed_cents(cents, total_digits)
    is_negative = truncated < 0
    magnitude = abs(truncated)
    digits = f"{magnitude:0{total_digits}d}"
    last_digit = int(digits[-1])
    overpunch = _NEG_OVERPUNCH[last_digit] if is_negative else _POS_OVERPUNCH[last_digit]
    return (digits[:-1] + overpunch).encode("ascii")


def decode_signed_zoned(raw: bytes) -> Decimal:
    """Decode an IBM signed zoned-decimal V99 field into an exact Decimal."""
    return Decimal(decode_signed_zoned_cents(raw)) * _CENT


def encode_signed_zoned(value: Decimal, total_digits: int) -> bytes:
    """Encode an exact Decimal (2 decimal places) into IBM overpunch zoned decimal."""
    cents = int((value / _CENT).to_integral_value())
    return encode_signed_zoned_cents(cents, total_digits)


def format_alphanumeric(value: str | bytes, width: int) -> bytes:
    raw = value.encode("ascii") if isinstance(value, str) else value
    if len(raw) >= width:
        return raw[:width]
    return raw.ljust(width, b" ")


def format_unsigned_int(value: int, width: int) -> bytes:
    modulus = 10 ** width
    return f"{abs(value) % modulus:0{width}d}".encode("ascii")
