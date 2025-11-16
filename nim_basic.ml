(* The game consists of two players and 'n' sticks initially on
   a heap. When Alice starts, she checks if there are any sticks on
   the heap. If there is none, Bob is the winner otherwise she performs
   her move i.e. picks up sticks from the heap. Now its Bob's turn to
   do the same. The two players continue taking turns. When a player finds
   the heap empty, the other player is declared the winner
*)

open Effect

type player = Alice
            | Bob

type _ eff += Move : (player * int) -> int eff
let move (p, i) = perform (Move (p, i))

exception Random_int_res of int

let log = Printf.printf

let r i () = Random.int i
let move_player x = let s = r x () in
                    try match s with
                         | 0 -> raise (Random_int_res 0)
                         | _ -> s
                     with
                     Random_int_res 0 -> 1

let run start =
   let run_move f =
        try f () with
          | effect Move (Bob, i), k -> move_player i
          | effect Move (Alice, j), k -> move_player j
    in
    let rec bob_turn n  = if n <= 0
                          then Alice
                          else let m = run_move (fun () -> move (Bob, n))  in
                               let r = n - m in
                               log "Bob picks up: %i sticks\n" m;
                               log "Next: Alice's turn with remaining sticks: %i\n" (n-m);
                               alice_turn r

    and alice_turn n  = if n <= 0
                        then Bob
                        else let m = run_move (fun () -> move (Alice, n)) in
                             let r = n - m in
                             log "Alice picks up %i sticks\n" m;
                             log "Next: Bob's turn with remaining sticks: %i\n" r;
                             bob_turn r
  in
  log "Total number of sticks: %i\n" start;
  alice_turn start

let () = let () = Random.self_init()
         in
         let r = (run 25) in
            match r with
           | Alice -> log "Alice is the winner\n"
           | Bob -> log "Bob is the winner\n"

