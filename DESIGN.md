# krisis: what is waiting for Christian's decision

krisis keeps one list: every question that waits for Christian to decide it, from whoever asks —
a request kleis holds for a security-key tap, a question from one of the manager agents — and
nothing else. It is the place to look to know what needs him, so it has one duty above all
others: **the list is true**. Something on it is still undecided; something decided, withdrawn
or expired is not on it.

It is not an inbox (angelia is), a tracker (taxis is) or a chat (Zulip is). A notification is
done when it is read; a decision is done when the one who asked says so, or when Christian has
answered it. That difference is the whole reason krisis is a service of its own.

## 1. A decision

| field | |
| --- | --- |
| `id` | krisis's own, random |
| `source`, `external_id` | who asked, and their name for it; unique together, so asking again is idempotent |
| `kind` | `approval` (decided elsewhere: kleis's page) or `question` (answered here) |
| `title` | one line |
| `body` | what the asker says about it, plain text with links; rendered escaped |
| `options` | for a question: the answers to choose from, or none for free text |
| `link` | for an approval: where it is decided; `https` only, shown in full |
| `asked_at`, `due`, `expires` | when; `due` orders the list, `expires` ends it |
| `status` | `open`, `answered`, `resolved`, `withdrawn`, `expired` |
| `answer` | Christian's, for a question: an option or text |

```
open ──Christian answers (question)──▶ answered ──asker reads it──▶ resolved
  ├──asker reports it decided (approval)──────────────────────────▶ resolved
  ├──asker withdraws────────────────────────────────────────────────▶ withdrawn
  └──expires passes─────────────────────────────────────────────────▶ expired
```

The list shows `open`, ordered by `due` and then age. `answered` is off the list at once: the
answer is the decision, whether or not the asker has picked it up yet.

## 2. Keeping it true

Every asker reports state, not events: "this is open", "this is decided", with the same
`(source, external_id)` each time. A report repeated, late or out of order cannot put back
something already closed — the transitions above only move forward — and a source that reports
its whole open set lets krisis close anything it no longer lists. That reconciliation is what
keeps the list true when a report is lost.

- **kleis approvals.** kleis is the truth: krisis lists a held request and links to its page;
  the tap there is the decision, and krisis never approves anything. kleis today announces a
  request only when it is held (`approvals.notify`), so krisis also needs, from kleis, an
  operator-only listing of what is pending — `GET /.kleis/v1/approvals?all`, metadata only: id,
  summary, grant, bearer, expiry — which krisis polls and reconciles against. (A kleis change.)
- **Agents' questions.** An agent asks through kleis, on an account of a `krisis` extension:
  `ask`, `read` (its own decisions and their answers), `withdraw`. krisis knows the asker from
  the API token kleis attaches, one per agent; an agent sees and withdraws only its own, and
  cannot answer anything.

## 3. Answers getting back

An agent reads its decision's state and answer (`GET /api/asked/<external_id>`) when it next
looks.
A resident that should not wait for its next wake-up gets one: krisis can tell orchestra, which
already wakes residents on a schedule (later; polling first).

## 4. Christian

- Signs in with pyle (OpenID Connect), as Zulip does: no password of krisis's own.
- One page, phone first: the open list; a question opens to its body, its options and a text
  box; an approval opens to its summary and a button to kleis's page.
- Live: the page updates when the list changes (server-sent events), and a count is available
  for a badge elsewhere (angelia, later).

## 5. Trust

What an agent writes is untrusted text: shown as text, never as markup; bounded; one line for
titles and options; no control characters, and none of the invisible or direction-changing ones
that make text show something other than what it says. An agent can only add to the list —
at most 50 open at once — and take back its own; only Christian's session answers.

An approval is shown with krisis's own words about a security key, so it is the one thing that
must not come from just anyone: an asker lists approvals only if the configuration gives it an
`approvalOrigin` (kleis's), and only with links under it. The agents ask questions. Approvals
are never decided here, so a compromised krisis can mislead but cannot approve.

The page is three fixed files; no request path is ever joined onto a directory.

## 6. The API

Every request carries `Authorization: Bearer <token>`; the configuration holds only SHA-256
hashes of the tokens (`krisis new-token`).

An asker — its name is the `source` of what it asks:

| | |
| --- | --- |
| `PUT /api/asked/<external_id>` | ask, or ask again: `kind`, `title`, `body`, `options`, `link`, `due`, `expires` |
| `GET /api/asked/<external_id>` | its state, and the answer once there is one |
| `POST /api/asked/<external_id>/resolve` | decided (an approval), or answer picked up (a question) |
| `DELETE /api/asked/<external_id>` | withdraw |
| `GET /api/asked` | its own, newest first |
| `PUT /api/asked` | `{"open": [external ids]}`: everything else of its that is open is resolved |

The owner:

| | |
| --- | --- |
| `GET /api/decisions` | what is waiting |
| `GET /api/decisions/<id>` | one decision |
| `POST /api/decisions/<id>/answer` | `{"revision": n, "answer": "…"}`; 409 if the question changed |

An asker cannot read the list or answer; the owner cannot ask. A refused transition is a 409
with the decision as it now stands.

## 7. Where it is

Done: the model and its transitions, the store, both APIs, the list page (polling every 15 s
while open), tests of the transitions, validation and store. Until pyle sign-in, the owner is
a token the page asks for once and keeps in the browser.

Next: sign-in through pyle; server-sent events; the kleis listing of pending approvals and a
reconciler; a `krisis` kleis extension for the agents; a NixOS module and krisis.merten.dev on
castor.
