(*
  Understanding Proof-of-Stake — OCaml + lablgtk3 GUI

  High-level structure:
  - Utility functions: hashing, hex encoding, timestamp formatting
  - Tab 1: Hash — live SHA‑256 of input text
  - Tab 2: Block — edit fields, toggle signature, compute hash and validity
  - Tab 3: Genesis — set stakes and initial validator, compute genesis hash
  - Tab 4: Blockchain — append blocks, tamper a block to observe invalidation
  - Tab 5: Validators & Stake — sliders and probability visualization
  - Tab 6: Randomness — seed evolution and weighted proposer selection
*)

open GMain
open Nocrypto

(* Convert a Cstruct.t (list of bytes) to its Hexadecimal Value (string) *)
let to_hex (cs : Cstruct.t) =
  let hex = Bytes.create (Cstruct.length cs * 2) in (*Allocate memory*)
  let hex_chars = "0123456789abcdef" in (*Reference for hex*)
  for i = 0 to Cstruct.length cs - 1 do (*For each byte*)
    let b = Cstruct.get_uint8 cs i in (*byte to int form (not value)*)
    Bytes.set hex (2 * i) hex_chars.[b lsr 4]; (*first 4 to hex by shifting the byte (8bits) to right by 4*)
    Bytes.set hex (2 * i + 1) hex_chars.[b land 0x0F] (*last 4 to hex*)
  done;
  Bytes.unsafe_to_string hex (*return hex string*)

(* Compute SHA‑256 of a string and return its lowercase hex encoding. *)
let sha256_string s =
  let cs = Cstruct.of_string s in 
  let d = Nocrypto.Hash.SHA256.digest cs in (*SHA hashing*)
  to_hex d

(* Format a Unix timestamp into a human-readable local time string. *)
let format_timestamp t =
  let tm = Unix.localtime t in
  Printf.sprintf "%04d-%02d-%02d %02d:%02d:%02d" (*Printf.sprintf returns the string*)
    (tm.Unix.tm_year + 1900) (tm.Unix.tm_mon + 1) tm.Unix.tm_mday
    tm.Unix.tm_hour tm.Unix.tm_min tm.Unix.tm_sec

(* Minimal, clear, MVU-like wiring for tab 1. *)

let build_hash_tab () =
  let v = GPack.vbox ~spacing:6 () in (*Create Vertical Box Container*)
  let _title = GMisc.label ~text:"Hash – The Foundation of Trust" ~packing:v#pack () in (*text and pack it (add the widget in v)*)
  let _desc = GMisc.label ~text:"Change input → see new SHA-256. A tiny change yields a very different hash." ~packing:v#pack () in
  let input = GEdit.entry ~text:"Change me to see the hash change" ~packing:v#pack () in (*editable text (input) and pack it*)
  let hash_label = GMisc.label ~text:("SHA-256: " ^ sha256_string input#text) ~packing:v#pack () in (*input_text to hash*)
  let ts_label = GMisc.label ~text:("Timestamp: " ^ format_timestamp (Unix.time ())) ~packing:v#pack () in (*current time*)
  input#misc#set_tooltip_text ( "Type any text here; the SHA-256 hash updates instantly."); (*hovering text*)
  hash_label#misc#set_tooltip_text ( "This is the 64-hex-character SHA-256 digest of the input above.");
  ts_label#misc#set_tooltip_text ( "Moment at which the current hash was computed.");
  let update () = hash_label#set_text ("SHA-256: " ^ sha256_string input#text) in (*fun to update hash*)
  let update_ts () = ts_label#set_text ("Timestamp: " ^ format_timestamp (Unix.time ())) in (*fun to update ts*)
  ignore (input#connect#changed ~callback:update); (*call update when input changed*)
  ignore (input#connect#changed ~callback:update_ts);
  v#coerce

(*   Module 2: Block (editor with validity & hashing)    *)
type block = {
  index : int;
  prev_hash : string;
  transactions : string;
  proposer : string;
  signature_valid : bool;
  block_hash : string;
}

let compute_block_hash index prev_hash transactions proposer signature_valid : string =
  let payload = Printf.sprintf "%d|%s|%s|%s|%b" index prev_hash transactions proposer signature_valid in
  sha256_string payload

let select_proposer stakes_a stakes_b =
  let total = max 0 (stakes_a + stakes_b) in
  if total = 0 then "None"
  else let r = Random.int total in
       if r < stakes_a then "Validator A" else "Validator B"

let validate_block b expected_prev =
  b.signature_valid && b.prev_hash = expected_prev && b.proposer <> "None"

let build_block_tab () =
  let v = GPack.vbox ~spacing:6 () in
  let _title = GMisc.label ~text:"Block – Structured Data and Authorship" ~packing:v#pack () in
  let _desc = GMisc.label ~text:"Edit fields, toggle signature, and validate."
      ~packing:v#pack () in

  let prev_hash_entry = GEdit.entry ~text:"" ~packing:v#pack () in
  let tx_entry = GEdit.entry ~text:"Tx: Alice → Bob : 10" ~packing:v#pack () in
  prev_hash_entry#misc#set_tooltip_text ("Paste the previous block's hash (or a placeholder). Must match for validity.");
  tx_entry#misc#set_tooltip_text ("Transactions or records included in this block.");

  let hb = GPack.hbox ~spacing:8 ~packing:v#pack () in (*horizontal box*)
  let rb_a = GButton.radio_button ~label:"Validator A" ~packing:hb#pack () in
  let _rb_b = GButton.radio_button ~group:rb_a#group ~label:"Validator B" ~packing:hb#pack () in
  let auto = GButton.check_button ~label:"Stake-weighted proposer" ~active:true ~packing:hb#pack () in
  rb_a#misc#set_tooltip_text ( "Pick Validator A as proposer (if not using stake-weighted).");
  auto#misc#set_tooltip_text ( "If checked, proposer is randomly selected with probability proportional to stake.");

  let sig_ok = GButton.check_button ~label:"Signature valid" ~active:true ~packing:v#pack () in
  let validate_btn = GButton.button ~label:"Validate" ~packing:v#pack () in
  let proposer_label = GMisc.label ~text:"Proposer: (pending)" ~packing:v#pack () in
  let hash_label = GMisc.label ~text:"Block Hash: (pending)" ~packing:v#pack () in
  let ts_label = GMisc.label ~text:"Timestamp: (pending)" ~packing:v#pack () in
  let valid_label = GMisc.label ~text:"Validity: Pending" ~packing:v#pack () in
  sig_ok#misc#set_tooltip_text ("Toggle to simulate a valid/invalid digital signature.");
  validate_btn#misc#set_tooltip_text ("Compute the block hash and check validity rules.");

  let compute_and_show () =
    let proposer =
      if auto#active then select_proposer 100 50
      else if rb_a#active then "Validator A" else "Validator B"
    in
    proposer_label#set_text ("Proposer: " ^ proposer);
    let block_hash = compute_block_hash 1 prev_hash_entry#text tx_entry#text proposer sig_ok#active in
    hash_label#set_text ("Block Hash: " ^ block_hash);
    ts_label#set_text ("Timestamp: " ^ format_timestamp (Unix.time ()));
    let b = { index = 1; prev_hash = prev_hash_entry#text; transactions = tx_entry#text;
              proposer; signature_valid = sig_ok#active; block_hash } in
    let ok = validate_block b prev_hash_entry#text in
    valid_label#set_text (if ok then "Validity: Valid" else "Validity: Invalid");
    valid_label#misc#modify_fg [`NORMAL, `NAME (if ok then "green" else "red")]
  in

  ignore (validate_btn#connect#clicked ~callback:compute_and_show);
  v#coerce

(* ---------------------------------------------------------
   Module 3: Genesis (stakes, initial validator, hash)
   --------------------------------------------------------- *)
type genesis = {
  stake_a : int;
  stake_b : int;
  initial_validator : string;
}

let genesis_hash g =
  let payload = Printf.sprintf "A=%d|B=%d|V=%s" g.stake_a g.stake_b g.initial_validator in
  sha256_string payload

let build_genesis_tab () =
  let v = GPack.vbox ~spacing:6 () in
  let _title = GMisc.label ~text:"Genesis – The Shared Starting Point" ~packing:v#pack () in
  let _desc = GMisc.label ~text:"Set initial stakes and select the initial validator. Then compute the genesis hash." ~packing:v#pack () in

  let hb1 = GPack.hbox ~spacing:8 ~packing:v#pack () in
  let stake_a_entry = GEdit.entry ~text:"100" ~packing:hb1#pack () in
  let stake_b_entry = GEdit.entry ~text:"50" ~packing:hb1#pack () in
  let _ = GMisc.label ~text:"(Stake A | Stake B)" ~packing:hb1#pack () in
  stake_a_entry#misc#set_tooltip_text ("Initial stake for Validator A.");
  stake_b_entry#misc#set_tooltip_text ("Initial stake for Validator B.");

  let hb2 = GPack.hbox ~spacing:8 ~packing:v#pack () in
  let rb_a = GButton.radio_button ~label:"Validator A" ~packing:hb2#pack () in
  let rb_b = GButton.radio_button ~group:rb_a#group ~label:"Validator B" ~packing:hb2#pack () in
  let auto = GButton.check_button ~label:"Auto-select (stake-weighted)" ~active:true ~packing:hb2#pack () in
  rb_a#misc#set_tooltip_text ("Choose A manually as the initial validator.");
  rb_b#misc#set_tooltip_text ("Choose B manually as the initial validator.");
  auto#misc#set_tooltip_text ("If checked, initial validator is chosen randomly weighted by stakes.");

  let create_btn = GButton.button ~label:"Create Genesis" ~packing:v#pack () in
  let validator_label = GMisc.label ~text:"Initial Validator: (pending)" ~packing:v#pack () in
  let hash_label = GMisc.label ~text:"Genesis Hash: (pending)" ~packing:v#pack () in
  let ts_label = GMisc.label ~text:"Timestamp: (pending)" ~packing:v#pack () in
  let status_label = GMisc.label ~text:"Status: Waiting for input" ~packing:v#pack () in
  create_btn#misc#set_tooltip_text ("Compute the genesis record and its hash from the inputs above.");

  let parse_int s default = try int_of_string s with _ -> default in (* Handling cases of non integer input *)

  let on_create () =
    let a = parse_int stake_a_entry#text 0 in
    let b = parse_int stake_b_entry#text 0 in
    let vldr =
      if auto#active then select_proposer a b
      else if rb_a#active then "Validator A" else if rb_b#active then "Validator B" else "None"
    in
    validator_label#set_text ("Initial Validator: " ^ vldr);
    let g = { stake_a = a; stake_b = b; initial_validator = vldr } in
    let h = genesis_hash g in
    hash_label#set_text ("Genesis Hash: " ^ h);
    ts_label#set_text ("Timestamp: " ^ format_timestamp (Unix.time ())); 
    let ok = (a >= 0 && b >= 0 && vldr <> "None") in
    status_label#set_text (if ok then "Status: Created" else "Status: Invalid input");
    status_label#misc#modify_fg [`NORMAL, `NAME (if ok then "green" else "red")]
  in

  ignore (create_btn#connect#clicked ~callback:on_create);
  v#coerce

(* Module 4: Blockchain (add blocks, tamper, validity) *)
type chain_block = {
  c_index : int;
  c_prev_hash : string;
  c_transactions : string;
  c_proposer : string;
  c_signature_valid : bool;
  c_hash : string;
  c_timestamp : float;
}

let compute_chain_block_hash i prev tx proposer sig_ok =
  sha256_string (Printf.sprintf "%d|%s|%s|%s|%b" i prev tx proposer sig_ok)

let validate_chain_block b prev_hash =
  b.c_signature_valid && b.c_prev_hash = prev_hash && b.c_proposer <> "None"

let build_blockchain_tab () =
  let v = GPack.vbox ~spacing:6 () in
  let _title = GMisc.label ~text:"Blockchain – Order, Continuity, and Validity" ~packing:v#pack () in
  let _desc = GMisc.label ~text:"Add blocks with stake-weighted proposers. Tamper a block to see downstream invalidation." ~packing:v#pack () in

  (* Controls row *)
  let controls = GPack.hbox ~spacing:8 ~packing:v#pack () in
  let stake_a_entry = GEdit.entry ~text:"100" ~packing:controls#pack () in
  let stake_b_entry = GEdit.entry ~text:"50" ~packing:controls#pack () in
  let _ = GMisc.label ~text:"(Stake A | Stake B)" ~packing:controls#pack () in
  let rb_a = GButton.radio_button ~label:"Validator A" ~packing:controls#pack () in
  let rb_b = GButton.radio_button ~group:rb_a#group ~label:"Validator B" ~packing:controls#pack () in
  let auto = GButton.check_button ~label:"Stake-weighted" ~active:true ~packing:controls#pack () in
  let add_btn = GButton.button ~label:"Add Block" ~packing:controls#pack () in
  stake_a_entry#misc#set_tooltip_text ("Set stake for Validator A used for proposer selection.");
  stake_b_entry#misc#set_tooltip_text ("Set stake for Validator B used for proposer selection.");
  rb_a#misc#set_tooltip_text ("Choose A manually as proposer when stake-weighted is off.");
  rb_b#misc#set_tooltip_text ("Choose B manually as proposer when stake-weighted is off.");
  auto#misc#set_tooltip_text ("If checked, proposer is selected randomly proportional to stake.");
  add_btn#misc#set_tooltip_text ("Append a new block to the end of the chain.");

  (* Chain view *)
  let scroll = GBin.scrolled_window ~vpolicy:`AUTOMATIC ~hpolicy:`NEVER ~packing:(fun w -> v#pack ~expand:true ~fill:true w) () in
  scroll#misc#set_size_request ~height:300 (); (* ensure visible area for the list *)
  let list_box = GPack.vbox ~spacing:6 ~packing:scroll#add_with_viewport () in
  let chain : chain_block list ref = ref [] in
  let count_label = GMisc.label ~text:"Blocks: 0" ~packing:v#pack () in

  let parse_int s d = try int_of_string s with _ -> d in

  let rec render () =
    let children = list_box#children in
    List.iter (fun w -> w#destroy ()) children;
    let rec aux prev_hash items =
      match items with
      | [] -> ()
      | b :: tl ->
        let frame = GBin.frame ~label:(Printf.sprintf "Block %d" b.c_index)
            ~packing:(fun w -> list_box#pack ~expand:false ~fill:false w) () in
        let inner = GPack.vbox ~spacing:2 ~packing:frame#add () in
        let info = GMisc.label ~text:(Printf.sprintf "Tx: %s\nProposer: %s\nHash: %s\nPrev: %s\nTimestamp: %s"
                                        b.c_transactions b.c_proposer b.c_hash b.c_prev_hash (format_timestamp b.c_timestamp)) ~packing:inner#pack () in
        let valid = validate_chain_block b prev_hash in
        info#misc#modify_fg [`NORMAL, `NAME (if valid then "green" else "red")];
        let actions = GPack.hbox ~spacing:6 ~packing:inner#pack () in
        let tamper_btn = GButton.button ~label:"Tamper tx…" ~packing:actions#pack () in
        tamper_btn#misc#set_tooltip_text ("Edit this block's transactions to observe downstream invalidation.");
        ignore (tamper_btn#connect#clicked ~callback:(fun () ->
          let dlg = GWindow.dialog ~title:(Printf.sprintf "Edit Block %d Tx" b.c_index) ~modal:true ~destroy_with_parent:true () in
          let entry = GEdit.entry ~text:b.c_transactions ~packing:dlg#vbox#pack () in
          ignore (dlg#add_button_stock `OK `OK);
          ignore (dlg#add_button_stock `CANCEL `CANCEL);
          match dlg#run () with
          | `OK ->
            let new_tx = entry#text in
            dlg#destroy ();
            let rec map_blocks acc = function
              | [] -> List.rev acc
              | x :: xs when x.c_index = b.c_index ->
                let new_hash = compute_chain_block_hash x.c_index x.c_prev_hash new_tx x.c_proposer x.c_signature_valid in
                let updated = { x with c_transactions = new_tx; c_hash = new_hash; c_timestamp = Unix.time () } in
                map_blocks (updated :: acc) xs
              | x :: xs -> map_blocks (x :: acc) xs
            in
            chain := map_blocks [] !chain;
            render ()
          | _ -> dlg#destroy ()
        ));
        aux b.c_hash tl
    in
    aux "GENESIS" !chain;
    count_label#set_text (Printf.sprintf "Blocks: %d" (List.length !chain));
    list_box#misc#show_all ();
    list_box#misc#queue_draw ()
  in

  let add_block () =
    let a = parse_int stake_a_entry#text 0 in
    let b = parse_int stake_b_entry#text 0 in
    let proposer = if auto#active then select_proposer a b else if rb_a#active then "Validator A" else if rb_b#active then "Validator B" else "None" in
    let index = List.length !chain + 1 in
    let prev_hash = match !chain with [] -> "GENESIS" | _ -> (List.nth !chain (List.length !chain - 1)).c_hash in
    let tx = Printf.sprintf "Transaction %d" index in
    let sig_ok = true in
    let h = compute_chain_block_hash index prev_hash tx proposer sig_ok in
    let blk = { c_index = index; c_prev_hash = prev_hash; c_transactions = tx; c_proposer = proposer; c_signature_valid = sig_ok; c_hash = h; c_timestamp = Unix.time () } in
    chain := !chain @ [ blk ];
    ignore (Glib.Idle.add (fun () -> render (); false))
  in

  ignore (add_btn#connect#clicked ~callback:add_block);
  render ();
  v#coerce

let main () =
  let _ = GtkMain.Main.init () in
  let window = GWindow.window ~title:"PoS Blockchain Tutorial" ~width:900 ~height:700 () in
  window#connect#destroy ~callback:GtkMain.Main.quit |> ignore;
  let notebook = GPack.notebook ~tab_pos:`TOP ~scrollable:true ~packing:window#add () in

  let add_tab title widget =
    let tab = GMisc.label ~text:title () in
    ignore (notebook#append_page ~tab_label:tab#coerce widget)
  in

  (* Tab 1: Hash (implemented) *)
  add_tab "1. Hash" (build_hash_tab ());

  (* Tab 2: Block (implemented) *)
  add_tab "2. Block" (build_block_tab ());

  (* Tab 3: Genesis (implemented) *)
  add_tab "3. Genesis" (build_genesis_tab ());

  (* Tab 4: Blockchain (implemented basic chain and tamper) *)
  add_tab "4. Blockchain" (build_blockchain_tab ());
  
  (* Tab 5: Validators & Stake (probability display) *)
  let build_stake_tab () =
    let v = GPack.vbox ~spacing:6 () in
    let _title = GMisc.label ~text:"Validators, Stake & Tokens – Probability" ~packing:v#pack () in
    let _desc = GMisc.label ~text:"Adjust stakes; probabilities update as stake/(A+B)." ~packing:v#pack () in
    let hb = GPack.hbox ~spacing:12 ~packing:v#pack () in
    let _a_lbl = GMisc.label ~text:"Stake A" ~packing:hb#pack () in
    let adj_a = GData.adjustment ~lower:0. ~upper:1000. ~step_incr:10. ~page_incr:100. ~value:100. () in
    let a_scale = GRange.scale `HORIZONTAL ~draw_value:true ~adjustment:adj_a ~digits:0
      ~packing:(fun w -> hb#pack ~expand:true ~fill:true w) () in
    let _b_lbl = GMisc.label ~text:"Stake B" ~packing:hb#pack () in
    let adj_b = GData.adjustment ~lower:0. ~upper:1000. ~step_incr:10. ~page_incr:100. ~value:50. () in
    let b_scale = GRange.scale `HORIZONTAL ~draw_value:true ~adjustment:adj_b ~digits:0
      ~packing:(fun w -> hb#pack ~expand:true ~fill:true w) () in
    let prob_lbl = GMisc.label ~text:"Probabilities: A – 66.7%, B – 33.3%" ~packing:v#pack () in
    let update () =
      let a = int_of_float a_scale#adjustment#value in
      let b = int_of_float b_scale#adjustment#value in
      let total = max 0 (a + b) in
      let pa = if total = 0 then 0.0 else (float_of_int a) /. (float_of_int total) *. 100.0 in
      let pb = if total = 0 then 0.0 else 100.0 -. pa in
      prob_lbl#set_text (Printf.sprintf "Probabilities: A – %.1f%%, B – %.1f%%" pa pb)
    in
    a_scale#misc#set_tooltip_text ("Drag to change Validator A's stake.");
    b_scale#misc#set_tooltip_text ("Drag to change Validator B's stake.");
    prob_lbl#misc#set_tooltip_text ("Selection probabilities if a single proposer is chosen.");
    update (); (* initial *)
    ignore (a_scale#connect#value_changed ~callback:update);
    ignore (b_scale#connect#value_changed ~callback:update);
    v#coerce
  in
  add_tab "5. Validators & Stake" (build_stake_tab ());

  (* Tab 6: Randomness & Proposer Selection *)
  let build_random_tab () =
    let v = GPack.vbox ~spacing:6 () in
    let _title = GMisc.label ~text:"Randomness & Proposer Selection" ~packing:v#pack () in
    let _desc = GMisc.label ~text:"Select proposer with a visible seed; selection is stake-weighted." ~packing:v#pack () in
    let hb1 = GPack.hbox ~spacing:8 ~packing:v#pack () in
    let stake_a_entry = GEdit.entry ~text:"100" ~packing:hb1#pack () in
    let stake_b_entry = GEdit.entry ~text:"50" ~packing:hb1#pack () in
    let _ = GMisc.label ~text:"(Stake A | Stake B)" ~packing:hb1#pack () in
    let seed_label = GMisc.label ~text:("Seed: " ^ (sha256_string (string_of_float (Unix.time ())))) ~packing:v#pack () in
    let select_btn = GButton.button ~label:"Select proposer" ~packing:v#pack () in
    let result_lbl = GMisc.label ~text:"Proposer: (pending)" ~packing:v#pack () in
    stake_a_entry#misc#set_tooltip_text ("Stake for Validator A.");
    stake_b_entry#misc#set_tooltip_text ("Stake for Validator B.");
    seed_label#misc#set_tooltip_text ( "Current randomness seed used to derive a pseudo-random choice.");
    select_btn#misc#set_tooltip_text ("Pick a proposer using the current seed and stakes. The seed then evolves.");
    let parse_int s d = try int_of_string s with _ -> d in
    let seed_ref = ref (sha256_string (string_of_float (Unix.time ()))) in
    let update_seed () =
      let new_seed = sha256_string (!seed_ref ^ string_of_float (Unix.time ())) in
      seed_ref := new_seed;
      seed_label#set_text ("Seed: " ^ new_seed)
    in
    let on_select () =
      (* derive a pseudo-rng from the seed to get a stable int *)
      let a = parse_int stake_a_entry#text 0 in
      let b = parse_int stake_b_entry#text 0 in
      let total = max 0 (a + b) in
      let proposer =
        if total = 0 then "None"
        else
          let digest = sha256_string !seed_ref in
          (* take first 8 hex chars as an int *)
          let take8 = String.sub digest 0 8 in
          let n =
            try int_of_string ("0x" ^ take8) with _ -> Random.int (max 1 total)
          in
          let r = n mod total in
          if r < a then "Validator A" else "Validator B"
      in
      result_lbl#set_text ("Proposer: " ^ proposer);
      update_seed ()
    in
    ignore (select_btn#connect#clicked ~callback:on_select);
    v#coerce
  in
  add_tab "6. Randomness" (build_random_tab ());

  window#show ();
  GtkMain.Main.main ()

let () = main ()