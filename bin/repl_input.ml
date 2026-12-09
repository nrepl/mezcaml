(* Delimiters end the token being completed. Besides whitespace,
   brackets and quotes, the set covers prefix syntax that sits
   directly against a symbol: Clojure's @deref, ^meta, ~unquote,
   #'var and `syntax-quote, Elixir's %Struct and &capture. Module
   separators (lists:reverse, clojure.string, str/join, Enum.map)
   stay in the token. One dialect-agnostic set on purpose: a
   mis-split token only costs a completion the server declines, so
   unlike form completeness below it earns no per-dialect
   machinery. *)
let is_delimiter = function
  | ' ' | '\t' | '(' | ')' | '[' | ']' | '{' | '}'
  | '"' | '\'' | '`' | ',' | ';' | '@' | '#' | '^' | '~' | '\\'
  | '&' | '%' -> true
  | _ -> false

let split_for_completion line =
  let n = String.length line in
  let rec token_start i =
    if i = 0 || is_delimiter line.[i - 1] then i else token_start (i - 1)
  in
  let s = token_start n in
  (String.sub line 0 s, String.sub line s (n - s))

type dialect = Lisp | Erlang | OCaml | Generic

(* Elixir is checked before Erlang: repartee reports both, and the
   dot rule must not win there. Elixir's do/end blocks can't be
   bracket-counted either, so it falls back to Generic. *)
let dialect_of_versions names =
  let has name = List.mem name names in
  if has "clojure" || has "babashka" || has "basilisp" || has "jank" then Lisp
  else if has "elixir" then Generic
  else if has "erlang" then Erlang
  else if has "ocaml" then OCaml
  else Generic

(* Helpers shared by the scanners below. [scan_quoted] returns the
   position just past the closing quote, or [None] when the input
   ends inside the quoted region (or on a dangling escape), in which
   case the form cannot be complete. *)
let rec skip_line input i =
  if i >= String.length input || input.[i] = '\n' then i
  else skip_line input (i + 1)

let rec scan_quoted input i quote =
  if i >= String.length input then None
  else
    match input.[i] with
      | '\\' ->
          if i + 1 >= String.length input then None
          else scan_quoted input (i + 2) quote
      | c when c = quote -> Some (i + 1)
      | _ -> scan_quoted input (i + 1) quote

(* Bracket/string scanner shared by the Lisp and Generic rules. With
   [lisp], ;-comments hide the rest of the line and a backslash
   starts a character literal (\a, \(, \newline). *)
let balanced ~lisp input =
  let n = String.length input in
  let rec scan i depth =
    if i >= n then Some depth
    else
      match input.[i] with
        | ';' when lisp -> scan (skip_line input (i + 1)) depth
        | '\\' when lisp -> if i + 1 >= n then None else scan (i + 2) depth
        | '"' ->
            (match scan_quoted input (i + 1) '"' with
               | Some j -> scan j depth
               | None -> None)
        | '(' | '[' | '{' -> scan (i + 1) (depth + 1)
        | ')' | ']' | '}' -> scan (i + 1) (depth - 1)
        | _ -> scan (i + 1) depth
  in
  match scan 0 0 with
    | Some depth -> depth <= 0
    | None -> false

(* Erlang forms end with a dot. The dot flag set here survives only
   across whitespace and %-comments to the end of the input, so 3.14
   is not a terminator, and neither is a dot inside a string, a
   quoted atom or a [$c] character literal. *)
let erlang_complete input =
  let n = String.length input in
  let rec scan i depth dot =
    if i >= n then Some (depth, dot)
    else
      match input.[i] with
        | '%' -> scan (skip_line input (i + 1)) depth dot
        | '$' -> if i + 1 >= n then None else scan (i + 2) depth false
        | ('"' | '\'') as quote ->
            (match scan_quoted input (i + 1) quote with
               | Some j -> scan j depth false
               | None -> None)
        | '(' | '[' | '{' -> scan (i + 1) (depth + 1) false
        | ')' | ']' | '}' -> scan (i + 1) (depth - 1) false
        | '.' -> scan (i + 1) depth true
        | ' ' | '\t' | '\n' -> scan (i + 1) depth dot
        | _ -> scan (i + 1) depth false
  in
  match scan 0 0 false with
    | Some (depth, dot) -> dot && depth <= 0
    | None -> false

(* OCaml phrases end with ;; as they do in its own toplevel, and
   nothing shorter can tell: "let f x =" has its brackets balanced.
   The ;; counts when only whitespace and comments follow it, outside
   strings, quoted strings ({|...|} and {id|...|id}) and comments,
   which nest and have strings of their own. A quote starts a
   character only when it closes like one, as 'a is a type variable. *)
let ocaml_complete input =
  let n = String.length input in
  let after_char i =
    if i + 2 < n && input.[i + 1] <> '\\' && input.[i + 2] = '\'' then i + 3
    else if i + 1 < n && input.[i + 1] = '\\' then
      match String.index_from_opt input (i + 2) '\'' with
        | Some j when j - i <= 6 -> j + 1
        | _ -> i + 1
    else i + 1
  in
  (* Past the quoted string that starts at [i], if one does. *)
  let after_quoted i =
    let rec id j =
      if j < n && (input.[j] = '_' || (input.[j] >= 'a' && input.[j] <= 'z'))
      then id (j + 1)
      else j
    in
    let bar = id (i + 1) in
    if bar >= n || input.[bar] <> '|' then `Not_one
    else
      let closing = "|" ^ String.sub input (i + 1) (bar - i - 1) ^ "}" in
      let length = String.length closing in
      let rec find j =
        if j + length > n then `Open
        else if String.sub input j length = closing then `Closed (j + length)
        else find (j + 1)
      in
      find (bar + 1)
  in
  let starts i text =
    i + String.length text <= n && String.sub input i (String.length text) = text
  in
  let rec scan i comments ended =
    if i >= n then comments = 0 && ended
    else if starts i "(*" then scan (i + 2) (comments + 1) ended
    else if comments > 0 && starts i "*)" then scan (i + 2) (comments - 1) ended
    else
      match input.[i] with
        | '"' ->
            (match scan_quoted input (i + 1) '"' with
               | Some j -> scan j comments (ended && comments > 0)
               | None -> false)
        | '{' ->
            (match after_quoted i with
               | `Closed j -> scan j comments (ended && comments > 0)
               | `Open -> false
               | `Not_one -> scan (i + 1) comments (ended && comments > 0))
        | '\'' -> scan (after_char i) comments (ended && comments > 0)
        | ';' when comments = 0 && starts i ";;" -> scan (i + 2) comments true
        | ' ' | '\t' | '\n' | '\r' -> scan (i + 1) comments ended
        | _ -> scan (i + 1) comments (ended && comments > 0)
  in
  scan 0 0 false

let complete dialect input =
  String.trim input <> ""
  && (match dialect with
        | Lisp -> balanced ~lisp:true input
        | Generic -> balanced ~lisp:false input
        | Erlang -> erlang_complete input
        | OCaml -> ocaml_complete input)
