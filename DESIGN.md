# krisis: what is waiting for a decision

krisis keeps one list for one person, its owner: every question that waits for the owner to
decide it, from whoever asks — a request held somewhere until the owner approves it, a question
from an agent working for them — and nothing else. It is the place to look to know what needs
the owner, so it has one duty above all others: **the list is true**. Something on it is still
undecided; something decided, withdrawn or expired is not on it.

It is not an inbox, a tracker or a chat. A notification is done when it is read; a decision is
done when the one who asked says so, or when the owner has answered it. That difference is the
whole reason krisis is a service of its own.

## 1. A decision

| field | |
| --- | --- |
| `id` | krisis's own, random |
| `source`, `external_id` | who asked, and their name for it; unique together, so asking again is idempotent |
| `kind` | `approval` (decided elsewhere, at its link) or `question` (answered here) |
| `title` | one line |
| `body` | what the asker says about it, plain text with links; rendered escaped |
| `options` | for a question: the answers to choose from, or none for free text |
| `link` | for an approval: where it is decided; `https` only, shown in full |
| `asked_at`, `due`, `expires` | when; `due` orders the list, `expires` ends it |
| `status` | `open`, `answered`, `resolved`, `withdrawn`, `expired` |
| `answer` | the owner's, for a question: an option or text |

```
open ──the owner answers (question)──▶ answered ──asker reads it──▶ resolved
  ├──asker reports it decided (approval)────────────────────────────▶ resolved
  ├──asker withdraws──────────────────────────────────────────────────▶ withdrawn
  └──expires passes───────────────────────────────────────────────────▶ expired
```

The list shows `open`, ordered by `due` and then age. `answered` is off the list at once: the
answer is the decision, whether or not the asker has picked it up yet.

## 2. Keeping it true

Every asker reports state, not events: "this is open", "this is decided", with the same
`(source, external_id)` each time. A report repeated, late or out of order cannot put back
something already closed — the transitions above only move forward — and a source that reports
its whole open set lets krisis close anything it no longer lists. That reconciliation is what
keeps the list true when a report is lost.

- **Approvals.** Whatever holds the request is the truth: krisis lists it and links to the
  page where it is decided, and krisis never approves anything. The holder, or a small job
  beside it, reports its pending set every so often and krisis closes the rest.
- **Questions.** An agent asks with a token of its own; krisis knows the asker from the token.
  An agent sees and withdraws only its own, and cannot answer anything.

## 3. Answers getting back

An agent reads its decision's state and answer (`GET /api/asked/<external_id>`) when it next
looks. Telling it sooner is for later; polling first.

## 4. The owner

- One page, phone first: the open list; a question opens to its body, its options and a text
  box; an approval opens to its summary and a button to the page where it is decided.
- The page refreshes the list every 15 s while it is open.
- The owner signs in through an OpenID Connect provider: krisis keeps no password. Where there
  is no provider, the owner is a token the page asks for once and keeps in the browser.
- Later: the page updates when the list changes (server-sent events), and a count for a badge
  elsewhere.

## 5. Trust

What an agent writes is untrusted text: shown as text, never as markup; bounded; one line for
titles and options; no control characters, and none of the invisible or direction-changing ones
that make text show something other than what it says. An agent can only add to the list —
at most 50 open at once — and take back its own; only the owner answers.

An approval is shown with krisis's own words about a security key, so it is the one thing that
must not come from just anyone: an asker lists approvals only if the configuration gives it an
`approvalOrigin`, and only with links under it. Agents ask questions. Approvals are never
decided here, so a compromised krisis can mislead but cannot approve.

The page is three fixed files; no request path is ever joined onto a directory.

Signing in is the authorization code flow with PKCE. `/login` makes a fresh `state`, `nonce`
and code verifier and keeps them in the browser, in an `HttpOnly` cookie for ten minutes, so
there is nothing on the server for strangers' sign-ins to crowd out; `/callback` reads them
back, only in that browser and only for that `state`, then exchanges the code at the provider's
token endpoint. The ID token that comes back is read, not verified: it arrives over TLS in
answer to krisis's own request (OpenID Connect Core §3.1.3.7), so what is checked is that it is
meant for this sign-in — issuer, audience, expiry, nonce, the level of the sign-in when one is
required — and that its `sub` is one of the configured owners, now as well as when the session
began. The session is a random token in an `HttpOnly`, `SameSite=Strict` cookie, kept only as a
hash; a change made with it must carry the page's own `Origin`. Over TLS both cookies are
`__Host-` ones, which no sibling site can set.

## 6. The API

An asker's request carries `Authorization: Bearer <token>`, and so may the owner's; the
configuration holds only SHA-256 hashes of the tokens (`krisis new-token`). The owner's page
uses the session cookie instead. A request without either is a 401, which names `/login` when
there is a provider.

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
| `DELETE /api/session` | sign out |

Signing in: `GET /login` sends the browser to the provider; the provider sends it back to
`GET /callback`, which is `<publicOrigin>/callback`, the redirect URI to register.

An asker cannot read the list or answer; the owner cannot ask. A refused transition is a 409
with the decision as it now stands.

## 7. Configuration

A JSON file, `--config` (default `config.json`):

```json
{
  "host": "127.0.0.1",
  "port": 8095,
  "dbPath": "krisis.db",
  "staticDir": "static",
  "publicOrigin": "https://decisions.example.org",
  "oidc": {
    "issuer": "https://id.example.org",
    "clientId": "krisis",
    "clientSecretFile": "/run/secrets/krisis-client",
    "owners": ["<the owner's sub at the provider>"],
    "acr": ["phr", "phrh"],
    "sessionHours": 12
  },
  "ownerTokenHash": "<sha-256 hex>",
  "askers": [
    { "name": "approvals", "tokenHash": "<sha-256 hex>",
      "approvalOrigin": "https://approvals.example.org" },
    { "name": "assistant", "tokenHash": "<sha-256 hex>" }
  ]
}
```

The owner needs a way in: `oidc` (with `publicOrigin`), `ownerTokenHash`, or both. Within
`oidc`, `issuer`, `clientId` and `owners` are required; without `clientSecretFile` the client is
a public one, held to PKCE alone. `acr` lists the sign-in levels accepted, each as the provider
writes it in its ID tokens and stronger ones included, since a provider may sign in at more than
was asked: they are asked of the provider as `acr_values` and required of the ID token, since a
request that only asks can be edited on its way through the browser. A sign-in by anyone not among the `owners` is refused with
their `sub`, which is how the first owner finds theirs. Each hash comes from its own
`krisis new-token`, which prints a token and its hash; no two principals may share a token.