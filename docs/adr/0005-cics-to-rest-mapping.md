# ADR-0005: CICS pseudo-conversations become stateless REST and React routes

## Status
Accepted (plan step s2.1)

## Context
The 17 online programs are pseudo-conversational: each ENTER re-enters the program with the COMMAREA
`CARDDEMO-COMMAREA` (COCOM01Y), which carries the user, the selected customer/account/card and the calling program.
Navigation is `XCTL` driven by menu options (COMEN02Y, COADM02Y) and PF keys.

## Decision
- COMMAREA → request DTOs plus a signed session token. User id and type are JWT claims (ADR-0008); selected keys
  are request fields and router state (account and card numbers never in a URL); `CDEMO-FROM-PROGRAM` is React Router `location.state.from`.
- First display (`EIBCALEN = 0`, `CDEMO-PGM-ENTER`) is a read: `GET`, or a side-effect-free `POST …/lookup` when the
  key is an account or card number; ENTER on a re-entered screen is `POST`/`PUT`/`DELETE`.
  No server-side conversation state.
- `XCTL` and PF-key navigation → React routes (architecture.md §7). ENTER submit, PF3 back, PF4 clear,
  PF5 save/delete, PF7/PF8 page, PF12 cancel by default; each is a button with the function key as shortcut. The
  action of a key on a screen comes from that program's `EVALUATE EIBAID` (on PF3,
  COUSR02C `UPDATE-USER-INFO` saves before returning).
- Browses (`STARTBR`/`READNEXT`/`READPREV`) → keyset pages, page size = BMS rows. ENDFILE ends the page: the rows
  read before it are returned with the flag for the exhausted direction false (`hasNext` paging forward, `hasPrev`
  paging back; the other flag is unchanged) and the COBOL message, as COTRN00C
  `PROCESS-PAGE-FORWARD` keeps the rows it already populated.
- `LINK`/`CALL` → in-process method calls; `WRITEQ TD` job submit (CORPT00C) → batch launch API.
- Service methods mirror COBOL paragraphs, e.g. COSGN00C `PROCESS-ENTER-KEY` → `processEnterKey`, COSGN00C
  `READ-USER-SEC-FILE` → `readUserSecFile`.

## Consequences
The UI keeps the same screens and flow without terminal state. Browser back/refresh is safe because every request is
self-contained.
