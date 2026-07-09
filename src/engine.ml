(* src/engine.ml *)

module type DOMAIN = sig
  type entity
  type features
  val id : entity -> string
end

module Make (D : DOMAIN) = struct
  module type RANKER = sig
    val name : string
    val score : (D.entity * D.features) list -> (D.entity * float) list
  end

  type ranker = (module RANKER)
  type ranker_role = Prior | Contextual

  type filter_node = {
    ranker : ranker;
    mutable enabled : bool;
  }

  type scorer_node = {
    ranker : ranker;
    mutable role : ranker_role;
    mutable weight : float;
    mutable enabled : bool;
  }

  type pipeline_node =
    | Filter of filter_node
    | Scorer of scorer_node

  type hybrid = {
    rankers : pipeline_node list;
    lr : float;
    decay : float;
  }

  type evaluated_role = EvalFilter | EvalScorer of ranker_role
  type feedback = Yes | No | Hide

  (* --- Utilities --- *)
  let clamp lo hi x = if x < lo then lo else if x > hi then hi else x
  let sigmoid z = 1.0 /. (1.0 +. exp (~-.z))

  (* --- Core Logic --- *)
  let apply_decay h =
    List.iter (function
      | Filter _ -> ()
      | Scorer s -> if s.enabled && s.role = Contextual then s.weight <- s.weight *. h.decay
    ) h.rankers

  let score_by_ranker h items =
    h.rankers
    |> List.filter (function Filter f -> f.enabled | Scorer s -> s.enabled)
    |> List.map (fun node ->
         match node with
         | Filter f ->
             let (module R) = f.ranker in
             let scores = R.score items |> List.to_seq 
                          |> Seq.map (fun (e, s) -> (D.id e, s)) |> Hashtbl.of_seq in
             (R.name, EvalFilter, 0.0, scores)
         | Scorer s ->
             let (module R) = s.ranker in
             let scores = R.score items |> List.to_seq 
                          |> Seq.map (fun (e, s) -> (D.id e, s)) |> Hashtbl.of_seq in
             (R.name, EvalScorer s.role, s.weight, scores)
       )

  let score_hybrid h items =
    (* Ensure uniqueness of entities based on their Domain ID *)
    let unique_entities = 
      List.fold_left (fun acc (ent, _) ->
        let eid = D.id ent in
        if List.exists (fun (e, _) -> D.id e = eid) acc then acc else (ent, eid) :: acc
      ) [] items |> List.rev 
    in
    
    let per_ranker = score_by_ranker h items in

    List.filter_map (fun (ent, eid) ->
      let is_filtered = List.exists (fun (_name, role, _weight, r_scores) ->
        match role with
        | EvalFilter -> (Option.value ~default:0.0 (Hashtbl.find_opt r_scores eid)) < 0.0
        | EvalScorer _ -> false
      ) per_ranker in

      if is_filtered then None
      else
        let final_score = List.fold_left (fun acc (_name, role, weight, r_scores) ->
          match role with
          | EvalFilter -> acc
          | EvalScorer _ ->
              let s = Option.value ~default:0.0 (Hashtbl.find_opt r_scores eid) in
              acc +. (weight *. s)
        ) 0.0 per_ranker in
        Some (ent, final_score)
    ) unique_entities

  let update_weights h items target_id fb =
    let target_opt = match fb with Yes -> Some 1.0 | No -> Some 0.0 | Hide -> None in
    match target_opt with
    | None -> ()
    | Some y ->
        let lambda = 0.01 in 
        let per_ranker = score_by_ranker h items in
        let total_score = List.fold_left (fun acc (_name, role, weight, r_scores) ->
          match role with
          | EvalFilter -> acc
          | EvalScorer _ ->
              let s = Option.value ~default:0.0 (Hashtbl.find_opt r_scores target_id) in
              acc +. (weight *. s)
        ) 0.0 per_ranker in
        
        let prob = sigmoid total_score in
        let error = y -. prob in

        List.iter (function
          | Filter _ -> ()
          | Scorer s ->
              if s.enabled && s.role = Contextual then begin
                let (module R) = s.ranker in
                let score_val = 
                  match List.find_opt (fun (name, _, _, _) -> name = R.name) per_ranker with
                  | Some (_, _, _, r_scores) -> Option.value ~default:0.0 (Hashtbl.find_opt r_scores target_id)
                  | None -> 0.0
                in
                let regularized_update = (s.weight *. (1.0 -. h.lr *. lambda)) +. (h.lr *. error *. score_val) in
                s.weight <- clamp (-1.0) 1.0 regularized_update
              end
        ) h.rankers

  (* --- Debug Utilities --- *)
  let string_of_role = function
    | Prior -> "prior"
    | Contextual -> "context"

  let debug_print_weights h =
    Printf.printf "\nCurrent weights:\n";
    List.iter (function
      | Filter f ->
          let (module R) = f.ranker in
          Printf.printf "  %-16s %-10s %.4f (Enabled: %b)\n" R.name "filter" 0.0 f.enabled
      | Scorer s ->
          let (module R) = s.ranker in
          Printf.printf "  %-16s %-10s %.4f (Enabled: %b)\n" R.name (string_of_role s.role) s.weight s.enabled
    ) h.rankers;
    Printf.printf "\n%!"
end