# CSSTRPFY business rules

Shared paragraph that maps the CICS attention identifier (EIBAID) to the CCARD-AID flags (`app/cpy/CVCRD01Y.cpy`). COPYed into
the PROCEDURE DIVISION of COACTUPC, COACTVWC, COCRDLIC, COCRDSLC and COCRDUPC, each of which PERFORMs it in 0000-MAIN after the commarea is initialized or restored from DFHCOMMAREA
(e.g. `app/cbl/COACTUPC.cbl:880-899`), so the mapped key is not overwritten by the restore.

## Business rules

| Paragraph | Rule | Source |
|---|---|---|
| YYYY-STORE-PFKEY | ENTER, CLEAR, PA1, PA2 and PF1-PF12 set the matching CCARD-AID flag. | L17-53 |
| YYYY-STORE-PFKEY | PF13-PF24 fold onto PF1-PF12 (PF13 = PF1, ..., PF24 = PF12). | L54-77 |
| YYYY-STORE-PFKEY | Any other AID sets no flag; the previous CCARD-AID value is left as it was. | L21-79 |

- **Assumption:** the web port maps keyboard shortcuts so that Shift+F1-F12 (PF13-PF24) behave as F1-F12.

<!-- BEGIN GENERATED SOURCE FACTS: do not edit below this line -->

## Source facts

Source: `app/cpy/CSSTRPFY.cpy` (85 lines). COPYed into the PROCEDURE DIVISION of: [COACTUPC](COACTUPC.md) (L4199), [COACTVWC](COACTVWC.md) (L913), [COCRDLIC](COCRDLIC.md) (L1416), [COCRDSLC](COCRDSLC.md) (L855), [COCRDUPC](COCRDUPC.md) (L1528).

| Paragraph | Lines |
|---|---|
| YYYY-STORE-PFKEY | L17-79 |
| YYYY-STORE-PFKEY-EXIT | L80-82 |
