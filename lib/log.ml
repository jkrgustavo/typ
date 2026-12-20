open Effect.Deep

type _ Effect.t += 
  | Msg : string -> unit Effect.t
  | Span_enter : string -> unit Effect.t
  | Span_exit : unit -> unit Effect.t

let debug fmt =
  Printf.ksprintf (fun s -> Effect.perform (Msg s)) fmt

let span (label: string) (f: unit -> 'a): 'a =
  Effect.perform (Span_enter label);
  Fun.protect ~finally:(fun () -> Effect.perform (Span_exit ())) f

let silent (f: unit -> 'a): 'a =
  match f () with
  | x -> x
  | effect (Msg _), k -> continue k ()
  | effect (Span_enter _), k -> continue k ()
  | effect (Span_exit _), k -> continue k ()

let to_stderr (f: unit -> 'a): 'a =
  let depth = ref 0 in
  let padding () = String.make (!depth * 2) ' ' in
  match f () with
  | x -> x
  | effect (Msg s), k ->
      Printf.eprintf "%s%s\n%!" (padding ()) s;
      continue k ()
  | effect (Span_enter s), k ->
      Printf.eprintf "%s> %s\n%!" (padding ()) s;
      incr depth;
      continue k ()
  | effect (Span_exit ()), k ->
      decr depth;
      continue k ()

