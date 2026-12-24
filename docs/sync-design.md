# efrit-sync: one agent session, many Emacsen (and t3code)

Design document, 2026-11-28. Decisions taken for the first release:

- Unit of sharing: **both** the agent session (as an event stream) and
  buffer text (CRDT), from the first release.
- Peers: **one person's Emacsen on several machines first**. Other
  people are a second identity class, designed for, built later.
- Transport: **SSH and TLS-with-pairing, both**.
- t3code: **full interop**. Emacs as a t3code viewer/approver client,
  and efrit as a t3code provider.

Status: 0.26.0 ships L0 and the read-only half of L1 (watch a session
from another Emacs); 0.27.0 ships the write half (drive, approve,
prompts answered from a peer); 0.28.0 ships the TLS transport, the
directory choices and who-granted in the grant history. The rest is
the plan.

## 1. What we learned from the two sources

### crdt.el (v0.3.5, 3428 lines, no tests)

Ideas worth taking:

- IDs as a **text property on the characters** (`crdt-id`), so a
  position survives concurrent edits and a cursor can be sent as an ID,
  not an integer.
- **One central relay**: every client talks to the host, the host
  re-broadcasts. That makes the host a sequencer and keeps the CRDT
  small. We keep this shape.
- **Capabilities** (`fcap`): a client never runs code on the host; it
  calls a named host command with a declared argument shape. We keep the
  idea and fix its holes.

Why it cannot be the base (details in the report of the same day):

- Write access is checked on the **client only**; the host applies any
  `insert`/`delete`/`process` it receives, under any user id. Sharing a
  shell buffer is remote command execution for every connected peer.
- `ready` makes the host `funcall` any `-mode` symbol a client names;
  overlay properties are read back as Lisp (`display` forms evaluate in
  redisplay). Both are code execution paths.
- Silent TLS → plaintext downgrade; `random` for the challenge;
  `string-equal` on the HMAC; binds `0.0.0.0`.
- Text properties are not replicated except an allowlist; a property
  change becomes delete+reinsert. Folds, images, widgets, `read-only`
  and `field` do not survive. An efrit agent buffer is all of those.
- Remote edits land in the local undo list; indirect buffers lose edits;
  concurrent deletes are not idempotent; site id and user id are
  confused in the block-merge check.

### t3code (TypeScript, Effect, SQLite)

Ideas worth taking:

- **Event-sourced projections**: the server serialises commands, commits
  events plus projections in one transaction, clients subscribe with a
  cursor and receive `snapshot` → `event*` → `synchronized`. Resume by
  `afterSequence`; past the replay window you get a fresh snapshot.
  Unknown event types advance the cursor and are skipped.
- **Whole-entity updates**: a streaming assistant message is sent as the
  full text so far with `streaming: true`, coalesced at 50 ms. No delta
  protocol to get wrong. We do the same for messages; tool rows likewise.
- **Scopes on a session token**, pairing by **one-time code** with a
  5-minute TTL, token exchange at `/oauth/token`, **DPoP** binding of
  the token to the device key, **per-device revocation**, 30-day
  sessions, short-lived WebSocket tickets so long-lived tokens never
  appear in a URL.
- `/.well-known/t3/environment` descriptor checked **before** any
  credential is sent; routes (LAN/VPN/relay) are hints, the
  `environmentId` is the truth.

What it does not give us:

- No multi-user: no presence, no per-user attribution, approve and drive
  are the same scope (`orchestration:operate`), first answer wins.
- Providers are **local stdio ACP subprocesses** only. No network
  provider registration.

## 2. Model

Three layers, each usable without the ones above it.

```
┌──────────────────────────────────────────────────────────┐
│ L3  t3code bridge: Emacs as client (viewer/approver),     │
│     efrit as provider (ACP over stdio shim → efrit-sync)  │
├──────────────────────────────────────────────────────────┤
│ L2  shared editing: CRDT text sync of ordinary buffers,   │
│     cursors, follow; positions are CRDT ids               │
├──────────────────────────────────────────────────────────┤
│ L1  session sync: the efrit event stream over the wire,   │
│     each Emacs renders its own agent buffer; commands     │
│     (send, steer, queue, answer prompt, cancel) go to     │
│     the host as capability calls                         │
├──────────────────────────────────────────────────────────┤
│ L0  peer link: identity, transport, framing, auth,        │
│     scopes, revocation.  Shared by L1–L3.                 │
└──────────────────────────────────────────────────────────┘
```

Vocabulary:

- **host**: the Emacs that runs the agent (the REPL loop, the sandbox,
  the tools, the grants). There is exactly one host per session.
- **peer**: another Emacs connected to the host.
- **device**: one Emacs process with one key pair.
- **identity**: a person. Phase 1 has one identity (the user) and many
  devices. Phase 3 adds more identities.

### 2.1 Why the agent buffer is an event stream, not a shared buffer

The agent buffer is rendered, not edited. Its text properties
(`efrit-type`, `efrit-id`, folds, `read-only`, `field`, images, widgets,
the SVG header) are local presentation of session state. Every Emacs
already knows how to render that state: `efrit-agent-integration.el`
subscribes to `efrit-publish` events and draws. So a peer that receives
the same events renders the same buffer with its own fonts, its own
folds, its own window size. Nothing crosses the wire that cannot be
printed and read. Streaming text, tool rows, notes, questions, review
rows, approval prompts: all events already.

What is not an event today and must become one: the user's own input
line (`efrit-agent--add-user-message` is called locally before
`efrit-repl-send`), the pending question state, the queue, the session
meta (model, approval level, directory), and the sandbox prompt. §4
lists the additions.

### 2.2 Why ordinary buffers are a CRDT

A file open in two Emacsen with two people typing has no single
renderer. There the crdt.el approach is right: ids on characters, host
as sequencer, inserts and deletes as messages. We write our own (L2),
smaller, with the host checking permissions and with idempotent deletes.
Agent buffers are **never** CRDT-shared; a peer that opens the host's
`*efrit[proj]*` gets the L1 rendering.

## 3. L0: peer link

### 3.1 Identity

- Each device has an **Ed25519 key pair** generated on first use
  (`efrit-sync-keygen`), stored under `efrit-data-directory/sync/`,
  mode 0600. Its public key fingerprint is the device id.
- The host keeps `sync/devices.json`: fingerprint → `{label, identity,
  scopes, created, last-seen, revoked}`. One identity in phase 1.
- Elisp cannot do Ed25519 without a module. Options, pick one at
  implementation time: (a) `ssh-keygen -Y sign` / `-Y verify` via
  `process-file` (OpenSSH ≥ 8.1, already everywhere he is); (b) GnuTLS
  through `gnutls` primitives Emacs does not expose; (c) `age`/`minisign`
  as external programs. **(a)** needs no new install and the keys are
  his SSH keys. Default: a dedicated `~/.ssh/efrit_sync_ed25519` per
  device, created by efrit with no passphrase prompt in Emacs's path
  (ssh-agent handles a passphrase if wanted).

### 3.2 Transports

Both from day one, same framing above them.

**ssh** (default). The peer runs
`ssh HOST emacsclient --socket-name efrit-sync -e '(efrit-sync-accept)'`
is wrong — emacsclient cannot carry a long-lived duplex stream. Instead:

- The host listens on a **Unix socket** `efrit-data-directory/sync/host.sock`
  (`make-network-process :family 'local`), mode 0600. Local only; nothing
  on a TCP port.
- The peer opens `ssh -W` is also wrong for a Unix socket on the far
  side; use `ssh -N -L /local/path:/remote/sync/host.sock HOST` for
  socket forwarding (OpenSSH ≥ 6.7 supports Unix-domain forwards), then
  connects to `/local/path`. Emacs starts the ssh process itself
  (`make-process`), with the user's ssh config, so VPN hostnames,
  jump hosts and keys work unchanged. TRAMP's method table is the source
  of the ssh command line (`tramp-get-method-parameter`), not a hand-made
  string.
- Identity over ssh: the Unix socket is reachable only by the OS user who
  owns the ssh session. That already proves "it is the user on a machine that
  holds their key". We **still** do the device handshake (§3.4), because
  scopes and revocation are per device, and because the same socket
  serves TLS peers later. ssh gives transport secrecy and a first factor;
  the device key gives the second.

**tls** (for a phone-shaped future and for machines without ssh to the
host; built in 0.28). The host listens on a TCP port bound to
**127.0.0.1 or a VPN address only** — never `0.0.0.0`
(`efrit-sync-tls-bind`, must be explicit; `efrit-sync-tls-bind-allowed-p`
refuses every-interface binds). Emacs cannot terminate TLS as a server:
`gnutls-boot` only initialises a client state (`GNUTLS_CLIENT` in
src/gnutls.c) and `:tls-parameters` applies to client connections. So
the host runs `socat` as a child (`openssl-listen:PORT,bind=ADDR,
cert=…,key=…,verify=0` → `UNIX-CONNECT:host.sock`): each TLS connection
is one more connection to the Unix socket, through the same handshake
and scope checks. No shell, argv only. Certificate: self-signed per
host (EC P-256, ten years, `openssl req -x509`), key 0600, made once.
Pinned by SHA-256 fingerprint on the peer at pairing time: the pairing
code becomes `CODE@HOST:PORT#PREFIX` (16 hex digits of the
fingerprint); the first connection must match the prefix and stores
the full fingerprint in `pins.json` (0600); every later connection
must present the same certificate or is closed before the handshake.
The peer's fingerprint comes from `gnutls-peer-status`'s PEM, hashed
in Lisp, with the Network Security Manager set aside for that open.
No CA, no hostname check, no downgrade path: a TLS failure is a
failure. The sandbox Emacs has no GnuTLS: the listener is tested
end-to-end with socat as the client, the pin logic with a stubbed
`gnutls-peer-status`.

Both transports deliver a byte stream; L0 framing sits on top.

### 3.3 Pairing

A device joins once:

1. On the host: `M-x efrit-sync-pair` shows a one-time code
   `EFRIT-xxxx-xxxx` (10 chars from `/dev/urandom` via
   `(secure-hash … (random t))` is **not** acceptable; read 16 bytes from
   `/dev/urandom` with `insert-file-contents-literally`, as the sandbox
   token code should too), **5-minute TTL**, plus the host's TLS
   fingerprint when TLS is on. The code is shown, copied to the kill
   ring, and may be sent over any channel the user trusts.
2. On the device: `M-x efrit-sync-connect HOST`, prompted for the code.
   The device sends `hello {device-pubkey, code-hmac}`: HMAC-SHA256 of
   the transcript (host fingerprint + device pubkey + nonce) keyed by the
   code. Constant-time compare on the host (`efrit-sync--ct-equal`, a
   loop over all bytes with `logxor`, not `string=`).
3. The host records the device with a **label** the device sends
   (`system-name` + Emacs pid by default) and the requested **scopes**
   (default: everything the pairing command allowed; `C-u` on the host
   side picks a narrower set).
4. From then on, every connection is the handshake in §3.4; the code is
   consumed.

Pairing over ssh skips nothing: the code still binds the device key to a
record with scopes.

### 3.4 Handshake and session

```
peer → host   hello     protocol=1 device=<fp> nonce-p=<32 B> capabilities=[…]
host → peer   challenge nonce-h=<32 B> host=<fp> protocol=1
peer → host   auth      sig = Sign(device-key, "efrit-sync-1" ‖ nonce-h ‖ nonce-p ‖ host-fp)
host → peer   welcome   session=<id> scopes=(…) identity=<name> expires=<time> capabilities=[…]
              or  bye   reason
```

- `capabilities` lists what the sender can do beyond protocol 1
  (`efrit-sync-capabilities`: `epoch`, `seq`, `expect`); each side keeps
  the intersection and sends the fields below only to a peer that
  announced them. A `hello` or `welcome` without the list is the old
  protocol: the link works, and the transcript notes that the other end
  is outdated. The protocol number stays 1 while the list carries the
  negotiation.

- Signature by `ssh-keygen -Y sign -n efrit-sync -f key` over the exact
  byte string; verified by `ssh-keygen -Y verify -n efrit-sync -f
  allowed_signers -I <identity>` where `allowed_signers` is written by
  the host from `devices.json`. Each call is one `process-file`; two per
  connection, fine.
- A session lasts for the connection. Tokens are not needed because the
  connection is authenticated end-to-end; nothing is stored on the peer
  except its key. (t3code needs tokens because browsers and phones
  reconnect through tunnels; we need them only when a relay appears.)
- **Revocation**: `M-x efrit-sync-devices` lists devices with last-seen;
  `r` revokes (sets `revoked`, rewrites `allowed_signers`, closes the
  live connection). Immediate.
- **Scopes** (strings, on the device record, checked by the host on every
  message, never trusted from the peer):

  | scope | allows |
  |---|---|
  | `session:read` | subscribe to sessions, receive events, read snapshots |
  | `session:drive` | send, steer, queue, cancel, change model/level/directory |
  | `session:approve` | answer sandbox prompts, limits prompts, review escalations, questions |
  | `buffer:read` | subscribe to shared ordinary buffers |
  | `buffer:write` | edit shared ordinary buffers |
  | `host:admin` | pair/revoke devices, list sessions, start/stop sharing |

  t3code collapses approve and drive into one scope and notes the gap.
  We keep them apart from the start because the phone-shaped case is
  "approve from the couch, do not drive": a lost phone should not be
  able to start turns.

### 3.5 Framing and encoding

- Each frame: 4-byte big-endian length, then a **JSON** object. Not
  printed Lisp: `read` on peer-supplied text is an eval-adjacent risk
  (`#.`, huge structures, `ignore-errors` stalls as in crdt.el). JSON via
  `json-parse-string` with `:object-type 'alist`, size-capped
  (`efrit-sync-max-frame` 4 MiB; a larger frame closes the connection
  with `bye too-large`).
- Every frame has `{"t": "<type>", "seq": N, …}`. Unknown `t` is skipped
  and acknowledged, so an older peer survives a newer host (t3code's
  `unknown-event`).
- No elisp values cross the wire. The host's event alists are converted
  by an explicit per-event serializer (`efrit-sync--event-json`) that
  drops anything not in that event's documented field list. Images,
  markers, buffers, closures never go; an image is a reference (`:media
  "media/<sha>.png"`) a peer may fetch with `media.get`.

### 3.6 Process on the host

`efrit-sync-host-mode` (global minor mode): opens the Unix socket (and
the TLS port if configured), accepts, runs the handshake per connection
in a process filter with a per-connection state struct
(`efrit-sync-peer`: process, device, scopes, subscriptions, cursor,
inbox buffer). All parsing is inside `condition-case`; any error in a
frame → `bye protocol` and close. One misbehaving peer never touches
another.

## 4. L1: session sync

### 4.1 The event log

The host keeps, per REPL session, an **append-only in-memory log** of
wire-shaped events with a sequence number, in addition to the live
`efrit-publish` bus. `efrit-sync` subscribes to `t` on the bus, maps each
event through the serializer, appends, and fans out to subscribed peers.
The log is bounded (`efrit-sync-log-max` 2000 events or 8 MiB per
session); past it, a peer that resumes too far back gets a snapshot.

The log is also written to the session's persist file as it grows
(`sessions/<id>.events.jsonl`), so a host restart followed by
`efrit-agent-resume` can replay the transcript to peers. This replaces
nothing: the existing `efrit-session-persist` JSON stays the model's
history; the event log is the rendering history.

### 4.2 Snapshot

`session.snapshot` carries what a peer needs to render from scratch:
the session id, title, project root (abbreviated and **redacted to the
project-relative form for non-admin peers**), model, approval level,
status, the queue (texts), the pending question (text + options +
multi), the transcript as the list of **turns**, each turn as its
events in order (user line, tool rows with results, notes, review rows,
the assistant text whole). That is what `efrit-agent-fold-history`
already walks; the snapshot is the same structure as data instead of
buffer text.

### 4.3 Events over the wire

Existing bus events that go out as-is (field-filtered):
`turn-start`, `text-end`, `tool-start`, `tool-result`, `note`,
`question`, `question-answered`, `steer`, `steered`, `steer-queued`,
`queued`, `status`, `review-start`, `review-verdict`,
`review-skipped`, `turn-complete`, `api-response` (usage only),
`approval-changed`, `model-changed`, `todos-changed`, `prompt-open`,
`prompt-closed`, `prompt-answered-unattended`.

`text-delta` is **not** sent as deltas. Like t3code: `message.updated`
with the full text so far every `efrit-agent-stream-flush-seconds`
(0.25.0 already coalesces locally; the wire uses the same timer) and a
final one on `text-end`. A peer replaces its streaming message body.
Simple, idempotent, resume-safe.

New events the host must publish (today these are local calls):

- `user-input` `:text :kind` (turn / steer / queued) — published where
  `efrit-agent--add-user-message` is called from a send path, so every
  Emacs draws the ❯ line, including the one that typed it (its local
  rendering becomes the subscriber, same as peers; one code path).
- `queue-changed` `:texts` — on enqueue, dequeue, drop, reroute.
- `prompt` `:prompt-id :kind :label :detail :options :default` — the
  sandbox / limits / review-escalation / diff-preview prompt, published
  by `efrit-with-prompt-turn` **before** the modal opens, with a stable
  id; `prompt-answered` `:prompt-id :answer :by`.
- `session-meta` `:model :approval :directory :title` on any change
  (today three separate events; the peer needs one shape).
- `media` `:id :mime :bytes` reference for images the model produced.

### 4.4 Commands from a peer

A peer never writes to the host's buffer. It sends commands; the host
runs them **as if typed**, through the same functions the keyboard uses,
under the peer's scope check:

| command | scope | host runs |
|---|---|---|
| `session.list` | session:read | enumerate agent buffers / sessions |
| `session.subscribe {id, after}` | session:read | snapshot or replay, then live |
| `session.send {text, mode}` | session:drive | idle → turn; waiting → the answer; busy → steer, or queue when `mode` is `queue` (0.27) |
| `session.cancel` | session:drive | `efrit-agent-cancel` (0.27) |
| `session.set {key, value}` | session:drive | `efrit-session-set-model` (one of the endpoint's list), `efrit-approval-set` (a level looser than `verify` also needs session:approve), `efrit-agent-set-directory` (a directory the host already works in, or under the current one) (0.27) |
| `session.answer-question {text}` | session:approve | `efrit-agent--answer-question` (0.27) |
| `prompt.answer {prompt, answer}` | session:approve | `efrit-prompt-answer-remote` (§4.5) (0.27) |
| `media.get {id}` | session:read | bytes (planned) |

Every reply echoes the request's type as `of` and its `ref`: `ok` with
what was done (`did`: sent/steered/queued/answered), or `denied` with
`scope` or `reason`.  An error inside a handler is a `denied`, never a
dropped link.

`session.send` carries the **peer's** editor context? No. The host's
`efrit-context-wrap-user-input` runs in the host's Emacs with the host's
target buffer. A peer that wants "this file" to mean its own buffer
sends it as an `@path` mention or a quoted region in the text. That is
honest about where the model's tools run (the directory≠target lesson of
0.24.0 applies across machines too).

### 4.5 Prompts answered from a peer

This is the part worth getting right; it is the phone-approval story.

`efrit-with-prompt-turn` opens a transient menu and blocks the turn in
a `recursive-edit` until a key answers. As built in 0.27:

1. The macro records the open prompt (`efrit-prompt--open`: id, label,
   session) for the body's duration.
2. The body registers how to apply an answer
   (`efrit-prompt-register-answerer FN OPTIONS KIND DETAIL`), which
   publishes `prompt` with the id, the options as `(NAME LABEL)` pairs
   and the detail text.  The sandbox menu offers
   once/session/project/no/deny-all/abort (a once-only line offers no
   standing grant); the limits menu once/session/project/no; the
   question chooser its items (a multi chooser takes several names);
   the diff preview approve/reject.  `e` (edit) and `w` (words) need
   the host's keyboard and are not offered.
3. A peer with `session:approve` draws the prompt as a row with a
   button per option and sends `prompt.answer`.  The host's
   `efrit-prompt-answer-remote` checks the id is the open prompt and
   the name is offered, marks the prompt answered, publishes
   `prompt-answered` with `:by` (the device label) and a transcript
   note, and runs FN from a timer, i.e. in the command loop where a key
   would run: FN records the answer and closes the menu
   (`transient--emergency-exit`), whose post-exit hook leaves the
   recursive edit as it does for a key.
4. First answer wins; later answers, a wrong id, an unknown name are
   refused (`stale`, `unknown-option`).  The sandbox outcome line adds
   `— by DEVICE`.  A peer that subscribes while a prompt is open gets
   the `prompt` event again after the replay.

Rules from `feedback_prompts_user_only` hold: no timeouts, no default on
close. A peer answering is still the user.  Not yet: the grant history
does not record who granted (the reviewer's confidence treats all
grants alike).

### 4.6 Rendering on a peer

`efrit-agent-mode` buffer named `*efrit[id@host]*`, with
`efrit-agent--repl-session` **nil** and buffer-local
`efrit-sync-peer--link`, `--meta`, `--queue`, `--prompt`.  The
existing render functions are reused by feeding the wire events to the
existing subscribers through a local `efrit-publish` with `:remote t`
and `:link` (the link object); `efrit-agent--event-buffer` routes such
events to the peer buffer of that link and session, never to a local
buffer of the same id, and the host side drops them (no echo loops).
Input, cancel and settings go through `efrit-sync-peer-mode` (RET,
M-RET, C-c C-k) and the buffer-local hooks
`efrit-agent-answer-function`, `efrit-agent-input-prompt-function`,
`efrit-agent-settings-remote-meta-function`,
`efrit-agent-settings-remote-set-function`: the agent buffer's own
widgets, 1–9 keys and menus deliver through them, so nothing was
duplicated.  The header shows `⇄ HOST ▾` (scopes, another session,
disconnect); its model, approval and folder buttons read the host's
meta and send `session.set`.

Follow mode (crdt.el's good idea): a peer may `follow` the host's point
in the agent buffer, i.e. keep the window at the same turn; cheap, sent
as `focus {turn-id}` events.

## 5. L2: shared editing of ordinary buffers

Built in 0.31.0 as `efrit-crdt.el` (the data structure, no
networking) and `efrit-sync-share.el` (host and peer sides over the
existing link). After crdt.el's data model (LogootSplit), without its
holes.

- **Ids** (`efrit-crdt`): a vector of 16-bit words `[d1 s1 d2 s2 …
  OFF]`, digits interleaved with site numbers, an offset last;
  lexicographic order, a prefix first. Characters typed in a row by
  one site share a *block* (one base, consecutive offsets) held as one
  text-property value over the run, so a thousand typed characters
  are one op. A block grows at its end only while it is *open*: a
  deleted tail or a hole in the middle closes it on every replica
  alike, a deleted head leaves the tail open. That rule, identical in
  the local and the remote delete, is what keeps three replicas'
  blocks equal after any interleaving (crdt.el's remote merge skipped
  the check and its local one compared the wrong id).
- **Site numbers** are per shared buffer, handed out by the host at
  subscribe (host 0, then 1, 2, …), never reused within a share.
- **Ops**: `insert {id, text, hint}` and `delete {ids: [[id, len]…],
  hint}`. A remote insert goes where its id sorts (a duplicate is
  stale); a remote delete removes only characters whose ids match and
  skips the rest — never a neighbour (crdt.el deleted whatever stood
  at the found position). Positions are found by a walk over the
  runs from the hint, ids compared, so the hint may be anything.
- **Undo**: remote edits are applied with `buffer-undo-list` bound to
  `t` and the list's positions are shifted afterwards, so `C-/` undoes
  your own typing and names the right text after a remote edit before
  it.
- **Capture**: `before-change-functions` records the ids about to go,
  `after-change-functions` assigns ids to what came; any error in the
  hooks becomes a `desync` op instead of silently removing the hook.
  Edits made under `with-silent-modifications` are not seen; the host
  sends a `buf.digest` (size + SHA-1, plus `seen`: site → last op
  sequence number taken) after each pause in typing
  (`efrit-sync-share-digest-seconds`, 5) and a replica whose digest
  differs asks for a snapshot (`buffer.resync`). A replica compares the
  digest only once the host's `seen` covers its own last sent frame.
- **Host** (`efrit-share-buffer`, `efrit-unshare-buffer`): the host is
  the sequencer. Commands `buffer.list`, `buffer.subscribe` → `ok
  {site, epoch}` + `buf.snapshot {runs, mode, file, digest, sites, epoch,
  seen}`, `buffer.unsubscribe`, `buffer.resync`, `buffer.cursor` (scope
  `buffer:read`); `buffer.op {epoch, seq, …}` (scope `buffer:write`):
  applied to the host's own replica, then fanned out as `buf.op {site,
  epoch, seq, …}` to the other subscribers; an op that fails to apply,
  or arrives out of sequence, gets `buf.reject` and a fresh snapshot for
  the sender (an invitation, `buf.stale`, for a peer with the `expect`
  capability, which then asks). `epoch` counts the host's
  identifications of the text (share start, every re-sync of all
  replicas); an op from another epoch is dropped on both sides. `seq`
  numbers a device's op frames per buffer; a gap or a repeat makes the
  receiver ask for a snapshot. `buf.sites` carries site → label;
  `buf.unshared` turns replicas read-only. A peer with `expect` accepts
  `sessions`, `snapshot` and `buf.snapshot` only after asking for them;
  the host sends `sessions.changed` and `buf.stale` instead of pushing.
- **Peer** (`efrit-sync-buffers`, `efrit-sync-open-buffer`): a replica
  buffer `*NAME@LINK*` enters the host's major mode only when its name
  is in `efrit-sync-share-modes` (a symbol from the wire is looked up,
  never called by name; otherwise `fundamental-mode`), is read-only
  without `buffer:write`, shows the others' points and regions as
  overlays labelled by device (ids on the wire, so they survive
  edits), and sends its own point at most every 0.3 s.
- **Refused**: buffers with a live process, comint/term/eshell/vterm
  buffers, agent buffers (those are shared as sessions), minibuffers.
  Not replicated: text properties, overlays, buffer-locals.
- **Reverse direction** (`efrit-sync-share-to-host`): a peer with
  `buffer:write` shares one of its buffers; the host makes a relay
  buffer `*shared NAME@LABEL*`, the authoritative replica, with the
  owner as site 1; the other peers open it like any shared buffer;
  only the owner may `buffer.unshare` it, and the relay ends when the
  owner's link drops.
- Tests: `test-crdt.el` (9: id order and generation, block
  extension, concurrent inserts in both delivery orders, unknown-id
  deletes, undo shifting, 3 replicas × 60 random rounds with rotating
  delivery orders, dump/load through JSON, silent-edit detection,
  detach) and `test-sync-share.el` (9, over the socket: snapshot and
  mode, edits both ways and concurrent, reader denied, cursors and
  labels, digest re-sync, unshare, refusals, mode allowlist, the
  reverse direction). A 12-seed × 4-replica × 150-round random run
  converged every time.

## 6. L3: t3code interop

### 6.1 Emacs as a t3code client (viewer / approver)

Three libraries, built in 0.29.0, no dependency on L0–L2 beyond the
rendering reuse:

- `efrit-websocket.el`: an RFC 6455 client over `open-network-stream`
  (plain or TLS, so `ws://` and `wss://`), masked frames, fragments,
  ping/pong, close codes, UTF-8 checked. Pure elisp, ~400 lines; it
  replaced the planned `websocket.el` dependency (efrit stays
  dependency-free, and the frames are small JSON).
- `efrit-t3-rpc.el`: t3code's Effect RPC envelope over that socket
  (`Request`/`Chunk`/`Exit`/`Ack`/`Interrupt`/`Pong`; one Ack per Chunk
  frame, since the server's window is eight), unary calls, streaming
  subscriptions with per-request handlers, and the auth bootstrap:
  `POST /oauth/token` (token exchange, bearer) with the pairing URL's
  `#token=`, the access token saved 0600 under `efrit-data-directory/t3/`
  per environment, then `POST /api/auth/websocket-ticket/rpc` (the bare
  route on 404) and `ws(s)://…/ws?wsTicket=…&orchestrationProtocol=2`.
  Not yet: the `/.well-known/t3/environment` probe before pairing, DPoP,
  token renewal (a bearer token cannot renew; pair again).
- `efrit-t3.el`: `efrit-t3-connect URL [PAIRING]`; the thread list from
  `orchestration.subscribeShell` (`⛨` on a thread that waits on an
  approval, those first; `●` on an open one; `R` connects again); a thread
  opens as an `efrit-agent-mode` buffer fed by
  `orchestration.subscribeThread`: the projection's `visibleTurnItems`
  drawn in order, then whole-entity events applied as upserts by id and
  redrawn in place (`turn-item.updated`, `runtime-request.updated`,
  `run.*`, `thread.*`); the last `sequence` goes back as `afterSequence`
  on a reconnect, so the transcript survives. Items map onto the agent
  buffer's own shapes: `user_message` → the `❯` line, `assistant_message`
  → Markdown (with a cursor while `streaming`), `reasoning` → a shadowed
  `∴` line, `command_execution`/`file_change`/`dynamic_tool` → a tool row
  with the output and the exit code's success, `approval_request` → a
  row with one button per option (`decision`, `label`, `warning`) that
  becomes `prompt — decision` once a `runtime-request.updated` settles
  it, `user_input_request` → the questions, answered by typing (the
  first question's id), `error` → the error face, the rest → a `·` line
  with the type. RET sends `message.dispatch` (`start_immediately`, or
  `steer_active` with the live run; M-RET `queue_after_active`;
  `commandId` = `messageId` = a UUIDv4; `creationSource` `mcp`), C-c C-k
  `run.interrupt {holdQueue}`, C-c C-a asks for a decision by name; the
  header's `⇄ t3 HOST` button has the connection's menu, the model /
  approval / folder buttons read the thread's `modelSelection`,
  `runtimeMode` and `branch`. What the server refuses (scope, state) lands
  in the buffer as a `⇄` warning line.
- Trademark: the library is "efrit-t3, an unofficial client for T3 Code";
  no T3 logo, plain-text mention only.
- Tests: `test-websocket.el` (9, against a stdlib Python ws server),
  `test-t3-rpc.el` (5) and `test-t3.el` (9) against
  `test/fixtures/t3-fake-server.py`, which speaks the three HTTP routes
  and the RPC envelope with two threads and one pending approval. Not
  yet run against a real t3code server.

Value: watch and approve Claude Code / Codex threads from Emacs; and,
through t3code's phone app, approve **t3-driven** agents from the phone.
It does not put efrit's own sessions on the phone; §6.2 does.

### 6.2 efrit as a t3code provider

t3code spawns providers as **local stdio ACP** subprocesses: one
JSON-RPC 2.0 object per line, no `Content-Length` framing, a stray
line on stdout ends the session. Built in 0.30.0:

- `bin/efrit-acp` (Python, standard library only; kept outside the
  repository, the path is in `.gitignore`, the tests skip without it):
  an ACP agent that is a paired efrit-sync device. It is a translator
  with no agent logic of its own:
  - ACP `initialize` → the v1 shape (`protocolVersion 1`,
    `agentCapabilities {loadSession false, promptCapabilities all
    false}`, `authMethods []`, `agentInfo efrit-acp`), so t3 waits on
    `session/prompt`'s `stopReason` rather than a v2 state stream.
    `authenticate` → `{}`; `session/load` → -32601 (t3 then starts a
    new session).
  - ACP `session/new` → `session.new` on the host (a new host command,
    scope `session:drive`): a fresh agent instance in one of the host's
    agent directories (by label, as `session.set` takes, or the first),
    then `session.subscribe` on it. The ACP session id is the shim's,
    the efrit session id stays on the host.
  - ACP `session/prompt` (its text blocks joined) → `session.send`; the
    line shows in the Emacs transcript as "LABEL sends: …". The
    prompt returns when the host's `turn-complete` arrives:
    `end_turn`, `cancelled` for `interrupted`, `max_tokens` passed
    through; `waiting-for-user` (a question) also ends the prompt, the
    client's next prompt answers the question (`session.send` reports
    `answered`).
  - Events → `session/update`: `message.updated` becomes
    `agent_message_chunk` deltas (the shim diffs the whole-message
    updates; a rewrite is re-sent on a new line); `tool-start` →
    `tool_call` (kind from a table of efrit's tool names: read / search
    / fetch / edit / delete / execute / think / other, title "tool:
    target", `rawInput`), `tool-result` → `tool_call_update`
    (completed / failed, the result as a text content block, cut at
    20 000 characters, `rawOutput`); `note` → a quoted line in the
    message stream (sync notes, our own echo, are dropped). efrit has
    no reasoning text on the bus, so no `agent_thought_chunk`.
  - `prompt` (a modal prompt with remote options: the sandbox menu,
    limits, a diff preview, a choice) → `session/request_permission`
    with a `toolCall` carrying the label and the detail and t3's four
    kinds mapped onto efrit's own option names: `once` = `allow_once`,
    `session` = `allow_always`, `no` = `reject_once`, `deny-all` =
    `reject_always` (a prompt with another vocabulary offers its names
    as allow/reject pairs). The client's `selected optionId` goes back
    as `prompt.answer`; `cancelled` becomes `abort` or `no`. First
    answer wins on the host as for any device; the transcript and the
    grant history say "by LABEL".
  - `question` (the model asks) → `session/elicitation` (a form with
    one `answer` string, `oneOf` the options when there are any); the
    form's answer → `session.answer-question`. Not
    `session/request_permission`: t3 renders a free-form question from
    a permission request only for its Antigravity flavor.
  - ACP `session/cancel` → `session.cancel`.
- Transports: a Unix socket path (same machine), `ssh:HOST` (the
  host's socket forwarded with `ssh -N -L`, `~/.ssh/config` applies),
  or `tls:HOST:PORT` (the host's socat listener, §3.2). A TLS pairing
  code sets the endpoint and pins the certificate's full fingerprint
  under the shim's state directory on first use; a changed certificate
  is refused before the handshake. The shim's own Ed25519 key is made
  with `ssh-keygen`, signatures with `ssh-keygen -Y sign`, like
  Emacs's; the pairing proof is the same HMAC.
- Configuration by flags or environment (`EFRIT_ACP_HOST`,
  `EFRIT_ACP_PAIRING`, `EFRIT_ACP_LABEL`, `EFRIT_ACP_DIRECTORY`,
  `EFRIT_ACP_STATE`, `EFRIT_ACP_REMOTE_SOCKET`, `EFRIT_ACP_LOG`); t3's
  provider settings carry an environment, so the pairing code and the
  host go there. `--check` connects and prints the host and scopes.
- Registered in t3 as a "Local ACP command" (the executable is
  `bin/efrit-acp` or a wrapper); no t3 code changes. t3 spawns one shim
  per thread and respawns it after an exit, so the shim keeps nothing
  across runs but its key and pins. The device shows in
  `efrit-sync-devices` under its label ("t3code@HOST" by default).
- What t3 then gives: efrit sessions on desktop, web and **phone**,
  with approvals landing in the prompt mailbox (§4.5) attributed to
  the shim's label. The t3 side cannot tell its own devices apart, so
  the attribution is "via t3code", not which phone. Acceptable for one
  identity; a limit to document for colleagues.
- Tests: `test-acp.el` (4) runs the real shim against this Emacs's
  host with the real `ssh-keygen` signer, driven by
  `test/fixtures/acp-fake-client.py` (initialize, session/new,
  session/prompt, permission and elicitation answers, cancel), the
  turn simulated by publishing events; one test pairs over the socat
  TLS listener with a TLS pairing code (the first end-to-end TLS
  client of the listener; Emacs's own TLS side is still untested in
  the sandbox). Not yet run against a real t3code.

## 7. Security, in one place

Threats and what answers them:

| threat | answer |
|---|---|
| anyone on the network connects | Unix socket (0600) by default; TLS port binds only an explicit address; pairing code TTL 5 min; device key required after pairing |
| stolen device key | per-device revocation, immediate; scopes limit blast radius (`session:approve` alone cannot start turns) |
| MITM on TLS | fingerprint pinned at pairing; no downgrade; failure is failure |
| peer makes the host run code | no Lisp on the wire (JSON); commands are a fixed table mapped to existing user-facing functions; mode names from the wire are allowlisted, never `funcall`ed; no shared process buffers |
| peer floods the host | frame size cap; per-peer inbox cap; rate limit on `session.send` (one in flight, the rest queued, same as the keyboard) |
| peer reads what it should not | project root sent project-relative unless `host:admin`; tool results already pass efrit's own redaction; `.efrit/`, `.ssh/`, auth files never leave the host (the sandbox's hard denies apply to `media.get` paths too) |
| who did what | every command and answer carries the device label into the transcript, the sandbox grant history and the log |
| the host's own sandbox | unchanged: a peer-sent turn runs under the host's approval level and grants; a peer with `session:drive` cannot raise the level above what its scope allows (`session.set approval` needs `session:approve` too for anything above `verify`) |
| prompts answered by nobody | prompts never time out; a peer answer is a user answer; unattended/YOLO policy unchanged |
| code in `display` properties, `keymap` from the wire | not possible: text properties are not replicated, rendering is local |

What we do **not** claim: protection against a compromised host OS user
(t3code says the same: a full session equals a shell as that user), or
against a malicious peer with `buffer:write` deleting a shared file's
text (that is what the scope grants; VC is the undo).

## 8. Milestones (each ships alone)

Done in 0.26.0: `efrit-sync-wire.el` (frames, event allowlist),
`efrit-sync-auth.el` (device key via `ssh-keygen`, pairing codes,
challenge/response, devices.json, scopes, revocation),
`efrit-sync-host.el` (Unix socket host, per-session event log, snapshot,
fan-out, `efrit-sync-pair`, `efrit-sync-devices`),
`efrit-sync-peer.el` (ssh socket forward from TRAMP's method table,
`efrit-sync-connect`, `efrit-sync-sessions`, read-only rendering).

Done in 0.27.0: the drive and approve commands with their scope and
value checks; prompts answered from a peer (§4.5) for the sandbox,
limits, question and diff-preview prompts; the peer's input line,
cancel, settings buttons, prompt rows and question buttons; the `⇄`
header button; `queue-changed`, `session-meta` on directory changes.
Tests: `test-prompt-remote.el` (12), `test-sync-host.el` (6, host and
several fake devices in one Emacs over the socket).

Done in 0.28.0: `efrit-sync-tls.el` (socat-fronted listener, explicit
bind, self-signed certificate, pairing code with endpoint and
fingerprint prefix, pins); `session-meta` carries the host's directory
labels and `session.set directory` takes one; grant history events
carry the answering device; the devices buffer shows listeners, live
links and what they watch. Tests: `test-sync-tls.el` (6).

Done in 0.29.0 (§6.1): `efrit-websocket.el`, `efrit-t3-rpc.el`,
`efrit-t3.el`; `efrit-http-post-json` takes a `:content-type` for the
form-encoded token exchange. Tests: `test-websocket.el` (9),
`test-t3-rpc.el` (5), `test-t3.el` (9), all against Python fixtures.

Done in 0.30.0 (§6.2): `bin/efrit-acp` and the host's `session.new`.
Tests: `test-acp.el` (4), the shim against the real host, once over
TLS.

Done in 0.31.0 (§5): `efrit-crdt.el`, `efrit-sync-share.el`, the
`buffer.*` host commands and `buf.*` frames, both directions. Tests:
`test-crdt.el` (9), `test-sync-share.el` (9).

Done in 0.32.0: follow mode and the shared-buffer list; `efrit-unshare-buffer`
from the peer that shared; the doctor's Sync layer and test-drive
section 13 (the automated pre-flight); the first colleagues slice:
identity on the pairing code and the device record, `IDENTITY via
LABEL` attribution, `session:propose` with Send/Drop rows on the host.
Tests: `test-sync-share.el` (11), `test-sync-host.el` (8),
`test-testdrive.el` (+1).

Done in 0.33.0 (after a review of ethermacs, an Etherpad client):
links reconnect with exponential backoff (2 s doubling to 60 s, 30
attempts, reset on welcome; never after `efrit-sync-disconnect` or a
refusal), a 20 s handshake stall closes the link, the same link object
comes back and its peer buffers and replicas subscribe again
(`efrit-sync-link-state-functions`); replicas keep an outbox while the
link is down and re-apply and send it on the host's fresh snapshot; the
host keeps a dropped peer's site number for the same device and keeps
a relayed share for the owner's return (60 s grace); edits go out as
one `ops` array per typing pause (100 ms idle, 2 s hard), both
directions, flat fields kept for a single op; author colours by CRDT
site, who-here, a check command (`buffer.digest`), a wire debug switch;
`test-sync-live.el` runs the peer side against a real host when
`EFRIT_TEST_SYNC_HOST` names it.  Tests: `test-sync-share.el` (18),
`test-sync-host.el` (11), `test-sync-live.el` (3, env-gated),
`test-testdrive.el` section 13 (+1 step).

1. **0.26 sync-core (L0 + L1 read)**: key, pairing, ssh transport over a
   Unix socket, handshake, scopes, revocation UI; event log + snapshot;
   `session.subscribe`; peer renders the agent buffer read-only, follows
   the turn. Testable in the sandbox with two Emacs processes over a
   Unix socket and a fake signer (the `ssh-keygen -Y` calls behind a
   function tests stub). Value: watch an agent on one machine from
   another.
2. **0.27 drive + approve (L1 write)**: `session.send/steer/queue/cancel/
   set`, `prompt`/`prompt.answer` with the mailbox and attribution,
   question answers. Value: approve from the other machine; the phone
   story via t3 comes in 4.
3. **0.28 TLS transport + devices UI polish** (done): socat-fronted TLS,
   pinning, explicit bind address; `efrit-sync-devices` dashboard; the
   host's directory list for the peer's folder menu; who-granted in the
   grant history.
4. **0.29 t3 client** (done): viewer + approver of t3 threads over an
   own WebSocket client; no external package.
5. **0.30 t3 provider** (done): `bin/efrit-acp` shim, ACP v1 subset,
   `session.new`.
6. **0.31 shared editing (L2)** (done): CRDT text, cursors, digest
   re-sync, mode allowlist, process-buffer refusal, the reverse
   direction through a host relay. Not done: follow mode.
7. Colleagues: identity on the device record, per-identity scopes,
   attribution everywhere, a "propose, owner sends" mode like t3's
   guest links (first slice done in 0.32.0: identity at pairing,
   `IDENTITY via LABEL`, `session:propose`). Not done: per-identity
   policy beyond scopes, a colleague's own view of their proposals.

Order rationale: 1–2 are the daily win and prove the event model; 3 is
needed before any non-ssh device; 4 and 5 are independent of each other
and of 6; 6 is the largest and the most testable in isolation, so it
goes last rather than first.

