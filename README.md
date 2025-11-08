# Understanding Proof‑of‑Stake (OCaml + lablgtk3)

An interactive, native GUI tutorial that demonstrates key Proof‑of‑Stake (PoS) concepts using OCaml and lablgtk3. It emphasizes functional clarity and pedagogy over protocol completeness.

## Build and Run

Requirements:
- OCaml 5.x
- dune
- lablgtk3, nocrypto, hex (the dune file already links these)

Commands:
```bash
# From the project root
dune build
# Run
dune exec ./main.exe
```

If you are on Windows/PowerShell:
```powershell
# From the project root
dune build
dune exec ./main.exe
```

## UI Overview

The app uses a notebook with six tabs. Each tab focuses on a single PoS concept and provides small, high‑signal interactions.

1) Hash – The Foundation of Trust
- Edit input text; see the SHA‑256 update immediately.
- Timestamp is shown for when the hash was computed.

2) Block – Structured Data and Authorship
- Edit previous hash and transactions.
- Choose proposer manually or via stake‑weighted selection.
- Toggle signature validity.
- Compute block hash and see validity result.

3) Genesis – The Shared Starting Point
- Set initial stakes for A and B.
- Choose the initial validator manually or using stake‑weighted selection.
- Compute a compact “genesis hash”.

4) Blockchain – Order, Continuity, and Validity
- Provide stakes and add blocks; each block shows: Tx, Proposer, Hash, Prev, Timestamp.
- “Tamper tx…” on any block to change its transactions; it recomputes that block’s hash and visually invalidates downstream blocks that depend on the previous hash link.

5) Validators & Stake – Probability
- Two sliders (A/B) control stakes.
- Live probability display: A = a/(a+b), B = b/(a+b).

6) Randomness – Seed Evolution and Weighted Selection
- Shows a current seed.
- Given stakes, selects a proposer using a value derived from the seed (stake‑weighted).
- After each selection, the seed evolves (hash of previous seed plus time), making subsequent draws independent.

## Code Map (main.ml)

Utility functions
- `to_hex (cs : Cstruct.t) : string` – Lower‑case hex of a Cstruct, no extra allocations beyond result.
- `sha256_string (s : string) : string` – SHA‑256 of `s` as a lower‑case hex string.
- `format_timestamp (t : float) : string` – Format Unix timestamp as `YYYY‑MM‑DD HH:MM:SS`.

Tab 1 – Hash
- `build_hash_tab () : GObj.widget` – Text entry + live SHA‑256 display + timestamp.

Tab 2 – Block
- `type block` – Minimal block model (`index`, `prev_hash`, `transactions`, `proposer`, `signature_valid`, `block_hash`).
- `compute_block_hash index prev_hash transactions proposer signature_valid : string` – Hash of visible block fields.
- `select_proposer stakes_a stakes_b : string` – Stake‑weighted proposer selection ("Validator A"/"Validator B"/"None").
- `validate_block (b : block) expected_prev : bool` – Checks signature flag, prev hash equality, and a non‑None proposer.
- `build_block_tab () : GObj.widget` – UI for editing block fields, computing hash, and checking validity.

Tab 3 – Genesis
- `type genesis` – Minimal genesis record (`stake_a`, `stake_b`, `initial_validator`).
- `genesis_hash (g : genesis) : string` – Hash of compact genesis serialization.
- `build_genesis_tab () : GObj.widget` – UI for stakes and initial validator, computes genesis hash.

Tab 4 – Blockchain
- `type chain_block` – Concrete on‑chain block with immutable `c_timestamp`.
- `compute_chain_block_hash i prev tx proposer sig_ok : string` – Hash of on‑chain block fields.
- `validate_chain_block (b : chain_block) prev_hash : bool` – Local validity against provided previous hash.
- `build_blockchain_tab () : GObj.widget` – Controls for stake‑weighted/manual proposer; append blocks; tamper transactions to see invalidation cascade. Renders a vertical list of frames, one per block.

Tab 5 – Validators & Stake
- `build_stake_tab () : GObj.widget` – Two sliders drive a probability readout: `a/(a+b)` and `b/(a+b)`.

Tab 6 – Randomness
- `build_random_tab () : GObj.widget` – Displays seed and provides stake‑weighted proposer selection. Seed evolves after each selection.

App wiring
- `add_tab title widget` – Helper that appends a new page to the notebook.
- `main ()` – Initializes GTK, constructs notebook tabs, and starts the event loop.

## Design Notes

- Determinism: Hashes derive strictly from visible fields. When you tamper a block’s transactions, only that block’s hash is recomputed; downstream blocks are re‑checked against the modified previous hash and turn invalid, illustrating immutability and chain linkage.
- Simplicity: The rules are intentionally minimal (e.g., signature is a boolean) to focus on the conceptual relationships rather than cryptographic details.
- Functional safety: Pure helpers (`sha256_string`, `format_timestamp`, hash builders) are side‑effect‑free and easy to test.

## Extending the Demo

- Fork‑choice: Add a second branch and a simple heaviest‑justified rule to choose the canonical head.
- Rewards/penalties: Track balances over time and show how honest behavior is rewarded while equivocation can be penalized.
- More validators: Replace A/B with a vector of validators and weights; visualize the distribution.

## License

MIT (or your preferred open‑source license).
