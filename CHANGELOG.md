# Changelog

All notable changes to Valet are documented in this file. The format follows
[Keep a Changelog](https://keepachangelog.com/en/1.1.0/), and the project
adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

### Added

- **SeedQR import**: a QR code button in the recovery phrase dialog fills in
  a 12-word phrase from a standard or compact SeedQR, for both restore
  options. The words are shown for review before the wallet is restored
  (#70).

### Fixed

- Choosing a backup directory or a backup file no longer closes the app when
  the system file picker can't be opened; a message is shown instead (#78).

### Security

- Screenshots and recent-apps previews are blocked while a recovery phrase
  is being typed or scanned.
- Keyboards and autofill services are told not to learn or save a recovery
  phrase which is being typed.

## [5.4.0] — Unreleased (versionCode 117 mainnet, 116 testnets)

### Added

- **Full address verification before sending**: the send flow shows the
  whole on-chain destination (each one for batch and hardware-wallet sends)
  before the final confirmation. The first send dialog shows the source
  wallet and the destination inline, and a BIP21 label or message stays
  under the title.
- **Fee review and recovery for on-chain sends**: when an Electrum server
  rejects a transaction for its relay fee, the dialog shows the minimum
  total fee the server reported and offers *Review fee*. A transaction that
  changed is shown again as a draft and signed again. If the broadcast
  status is unknown, the pending txid is kept and a retry is blocked until
  the user confirms they checked it, so a payment is not sent twice.
- **Wallet state export** (Settings → *Export wallet state*): writes
  `misc.db`, `essential.db` and app metadata into one file encrypted with
  ChaCha20-Poly1305 under a key derived from the seed. The wallet secret is
  removed from the copy and the copy is vacuumed; the public graph database
  is left out. `scripts/decrypt_wallet_state.py` decrypts it on a desktop
  (see `WALLET_STATE_EXPORT.md`).
- `scripts/electrum-checkpoints.py` regenerates the Electrum block
  checkpoints.

### Changed

- Receive and channel-close screens show full addresses in the same style
  as the send flow.
- The send and confirm dialog headers were simplified; the badge was
  removed from the confirmation screen.

### Fixed

- Changing the Electrum server while channels are open is no longer
  blocked on mainnet; that guard now applies only to signet.

### Security

- Signing checks that each UTXO key derived from the master key matches the
  stored public key, and refuses to sign on a mismatched derivation path.
  Watching wallets skip the check.

### Build & packaging

- `versionName` `5.3.0` → `5.4.0`, `versionCode` `115` → `117` (mainnet),
  `114` → `116` (testnets).
- The build-tools version is set in one place.

## [5.3.0] — 2026-10-28 (versionCode 115 mainnet, 114 testnets)

Includes the 5.2.0 work (PR #69), which was never released on its own.

### Added

- **Signet support**: a signet flavor with Mutinynet as the default and an
  option for a custom signet.
- Channel re-sync and Lightning graph re-sync in Settings.
- On-chain fee rates can be set in fractions of a sat/vB.
- Tapping the price refreshes it.

### Changed

- Reconnection to peers retries more aggressively.
- Broadcast and re-broadcast of on-chain transactions are more reliable.
- LNURL requests are retried.
- QR code scanning was improved (#33).
- Smaller margins on the channel-open screen; badge alignment fixed.
- Tor updated; build tools upgraded.

### Fixed

- Interoperability bugs with LND peers.
- Backup recovery: reading a backup file or a pending backup no longer
  crashes.
- Stale UTXOs left in the wallet.
- The wallet transactions migration runs in the right order.
- Layout bugs after the SDK version bump.
- Localisation fixes.

### Build & packaging

- Deterministic Scala builds and F-Droid build tooling: APKs are signed
  with `--alignment-preserved true` and checked with `apksigcopier` (#68).

## [5.1.2] — 2026-08-27 (versionCode 111 mainnet, 110 testnets)

Security review and F-Droid fix (PR #67).

### Fixed

- Force-close and backup handling.
- Transaction ordering and transactions shown under the wrong type.
- Lightning graph sync with peers that do not support feature 7, and a
  sync that came back empty.
- The re-sync button.
- A "no such hosted channel host" error.
- Permissions and payment info.

### Changed

- Stale peers and the local node were removed from defaults; Electrum
  server list updated.
- Wallet setup screen and main screen were adjusted.

### Security

- Recovery phrase words can no longer be copied to the clipboard, and the
  phrase is no longer kept in memory while the app runs: it is loaded from
  the database only when the user views it.
- Wallet secrets are encrypted with an Android Keystore key where the
  device supports it.

### Build & packaging

- Fixed build reproducibility for F-Droid.

## [5.1.1] — 2026-07-31 (versionCode 109 mainnet, 108 testnets)

Same app as 5.1.0, rebuilt for the F-Droid release (#65) with updated JDK
in the release container and workflow (#66). The build still reports
`versionName` `5.0.0`.

## [5.1.0] — 2026-07-31 (versionCode 109 mainnet, 108 testnets)

The build reports `versionName` `5.0.0`.

### Added

- **Network flavors**: testnet3, testnet4 and regtest builds next to
  mainnet, with their own assets and version codes.
- A custom Electrum node can be set during setup.
- Ukrainian translation.

### Changed

- The dead *Rate us* link was replaced with a community support link.
- Bitpay was dropped from the fiat rate providers.
- Gradle and its plugins updated; lint added to the build.
- Release APKs can be built from a manually triggered workflow.

### Fixed

- Electrum bookkeeping of pending requests when a scripthash response
  arrives.
- LNURL bugs and their error messages; a zero-value output.
- An installation bug.
- Crypto API calls that broke after the toolchain update.

## [5.0.0] — 2026-04-27 (versionCode 106)

This is a major release: it ships zero-fee-HTLC anchor channels, modern
channel-type negotiation, SCID-alias support, hardened Tor privacy, and a
broad reliability sweep. Submarine swaps have been removed.

### Added

- **Zero-fee HTLC anchor channels** (`option_anchors_zero_fee_htlc_tx`).
  New channels negotiate the zero-fee variant when the peer supports it,
  with a fallback to legacy anchors and finally `option_static_remotekey`.
- **Channel type negotiation** (`option_channel_type`): explicit `channel_type`
  TLV in `open_channel` / `accept_channel`, honoured on the fundee side.
- **SCID alias support** (`option_scid_alias`):
  - `FundingLocked` (a.k.a. `channel_ready`) now carries our locally
    generated alias in TLV type 1.
  - `ChannelUpdate` messages addressed to the negotiated remote alias are
    accepted alongside the on-chain SCID.
- New `stableAlias(channelId)` helper deterministically derives our alias
  from the first 8 bytes of `channelId`, masked to 48 bits so the value
  always fits the unsigned BOLT-2 SCID range.

### Changed

- **Tor privacy hardening**:
  - `NodeAddress.Tor2` / `Tor3` / `Domain` now use
    `InetSocketAddress.createUnresolved` so `.onion` and clearnet hostnames
    are never resolved locally before being handed to the SOCKS5 proxy.
  - `ElectrumClient` Netty bootstrap installs `NoopAddressResolverGroup`
    *before* `connect()` so the resolver swap actually takes effect.
  - `TorConnectionProvider` uses `Context.RECEIVER_NOT_EXPORTED` on
    Android 13+ and unregisters previous broadcast receivers to prevent
    leaks across reconnect attempts.
- **CommsTower resilience**: decoding an `UnknownMessage` no longer throws
  when a peer sends a tag we don't recognise (e.g. removed swap tags or
  experimental extensions). `LightningMessageCodecs.decode` returns the
  original message on unknown tags, and `CommsTower` additionally wraps
  the call in a `try/catch` as defence-in-depth against malformed payloads.
- **`fundingLockedTlvCodec`** now encodes/decodes the alias as
  `uint64overflow` instead of `int64`, matching BOLT-2 `short_channel_id`
  unsigned-u64 semantics.
- **`ChannelUpdate` filter** in `ChannelNormal` no longer accepts updates
  for arbitrary SCIDs from the same peer. Updates are accepted only when
  `shortChannelId` matches the channel's real SCID, our local alias, or
  the negotiated remote alias — preventing cross-channel `updateOpt`
  contamination when `ChannelMaster` broadcasts updates to all channels of
  a peer.
- **Force-close path**: `Helpers` no longer throws when constructing a
  force-close that would otherwise produce a Java stack trace in the UI.
- **Dust handling**: dust outputs are kept inactive rather than discarded;
  reverted an over-aggressive dust threshold change introduced earlier in
  the cycle.
- Updated Electrum server list, checkpoints, and chain-hash validation;
  removed obsolete sync nodes.
- Refreshed app-lock activity layouts (`applock__activity_lock_creation`,
  `applock__activity_unlock`).

### Removed

- **Submarine swaps**: `SwapIn`, `SwapOut`, address handlers and chainswap
  flows have been removed (`SwapInHandler`, `SwapInAddressHandler`,
  `SwapOutHandler`, `SwapOutFeeratesHandler`, related codecs).
- Old / unmaintained chain sync nodes purged from defaults.

### Fixed

- SQLite crash on first start; reverted ad-hoc query changes that caused
  startup failures on fresh installs.
- Genesis-block / chain-hash check on testnet builds.
- Old-SDK build break.
- Misc. CI workflow stabilisation.

### Security & privacy

- Closed two DNS-leak vectors that could have exposed `.onion` peer
  addresses to the system resolver before the SOCKS5 handoff.
- Hardened message-decoding path against malicious or malformed peer TLVs.

### Build & packaging

- `versionName` bumped from `4.4.4` → `5.0.0`, `versionCode` `105` → `106`.
- `.gitignore` extended; `.claude/settings.local.json` removed from the tree.

---

## Earlier releases

Prior versions (≤ 4.4.4) are not documented in this file. See `git log`
for history before 5.0.0.
