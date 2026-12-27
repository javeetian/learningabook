(** 课堂模式协议层：消息 JSON 编解码、房间码、教材指纹、测验题库解析与判分。
    该模块不依赖 Bogue/GUI，便于单元测试。 *)

(* ── 基础类型 ── *)

type book_info = {
  bi_hash : string;
  bi_title : string;
  bi_author : string;
}

let empty_book = { bi_hash = ""; bi_title = ""; bi_author = "" }

type highlight = {
  hl_chapter : int;
  hl_start : int;
  hl_end : int;
  hl_color : string;
  hl_style : string;
  hl_text : string;
}

type member = {
  m_id : string;
  m_name : string;
  m_role : string;
  m_book_hash : string;
  m_book_title : string;
}

type chat_message = {
  c_id : string;
  c_from : string;
  c_role : string;
  c_text : string;
  c_page : int;
  c_ts : float;
}

type hand = {
  hand_student_id : string;
  hand_student_name : string;
}

type question_kind = Q_single | Q_multiple | Q_truefalse | Q_fill

type answer =
  | A_single of int
  | A_multiple of int list
  | A_truefalse of bool
  | A_fill of string

type question = {
  q_id : string;
  q_kind : question_kind;
  q_prompt : string;
  q_options : string list;
  q_answer : answer;
}

type quiz = {
  quiz_id : string;
  quiz_title : string;
  quiz_time_limit : int;  (* 秒，0 表示不限时 *)
  quiz_questions : question list;
}

type question_stat = {
  qs_id : string;
  qs_prompt : string;
  qs_correct : int;
  qs_answered : int;
  qs_option_counts : int list option;
}

type message =
  | Hello of {
      h_name : string;
      h_student_id : string;
      h_room : string;
      h_book : book_info;
    }
  | Welcome of {
      w_teacher : string;
      w_room : string;
      w_page : int;
      w_total_pages : int;
      w_book : book_info;
      w_locked : bool;
      w_members : member list;
      w_highlights : highlight list;
    }
  | Participants of member list
  | Beacon of {
      b_page : int;
      b_total_pages : int;
      b_book : book_info;
      b_locked : bool;
      b_highlights : highlight list;
    }
  | Chat of chat_message
  | Quiz_start of quiz
  | Quiz_answer of {
      qa_student_id : string;
      qa_student_name : string;
      qa_quiz_id : string;
      qa_answers : answer option list;
      qa_score : int;
      qa_total : int;
    }
  | Quiz_stats of {
      qst_quiz_id : string;
      qst_total_students : int;
      qst_submissions : int;
      qst_average : float;
      qst_per_question : question_stat list;
    }
  | Quiz_end of { qe_quiz_id : string }
  | Hand_raise of { hr_up : bool }
  | Hands of hand list
  | Error_msg of string
  | Leave
  | Ping
  | Pong

(* ── 房间码 ── *)

let room_code_alphabet = "ABCDEFGHJKLMNPQRSTUVWXYZ23456789"
let room_code_length = 6

let normalize_room_code (s : string) : string =
  String.trim s |> String.uppercase_ascii

let room_code_valid (s : string) : bool =
  let s = normalize_room_code s in
  String.length s = room_code_length
  && String.for_all
       (fun c -> String.contains room_code_alphabet c) s

let generate_room_code () : string =
  let st = Random.State.make_self_init () in
  let n = String.length room_code_alphabet in
  String.init room_code_length (fun _ ->
    room_code_alphabet.[Random.State.int st n])

(* ── 教材指纹 ── *)

let fingerprint_cache : (string * float * int, string) Hashtbl.t =
  Hashtbl.create 8
let fingerprint_mutex = Mutex.create ()

let read_file_slice (path : string) (offset : int) (len : int) : string =
  let ic = open_in_bin path in
  Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
    seek_in ic offset;
    let avail = in_channel_length ic - offset in
    let n = max 0 (min len avail) in
    really_input_string ic n)

(** 教材指纹：文件大小 + 头尾各 64KB 的 SHA-256；对同一文件内容稳定且计算很快 *)
let book_fingerprint (path : string) : string =
  let path = String.trim path in
  if path = "" || not (Sys.file_exists path) then ""
  else
    try
      let st = Unix.stat path in
      let size = st.Unix.st_size in
      let mtime = st.Unix.st_mtime in
      let key = (path, mtime, size) in
      Mutex.lock fingerprint_mutex;
      let cached = Hashtbl.find_opt fingerprint_cache key in
      Mutex.unlock fingerprint_mutex;
      match cached with
      | Some h -> h
      | None ->
          let head = read_file_slice path 0 65536 in
          let tail_off = max 0 (size - 65536) in
          let tail =
            if size <= 65536 then "" else read_file_slice path tail_off 65536
          in
          let digest =
            Sha256.digest_string_hex
              (Printf.sprintf "labb-book-v1:%d:" size ^ head ^ tail)
          in
          Mutex.lock fingerprint_mutex;
          Hashtbl.replace fingerprint_cache key digest;
          Mutex.unlock fingerprint_mutex;
          digest
    with _ -> ""

(* ── JSON 工具 ── *)

let str k fields default =
  match List.assoc_opt k fields with Some (`String s) -> s | _ -> default

let int k fields default =
  match List.assoc_opt k fields with
  | Some (`Int i) -> i
  | Some (`Float f) -> int_of_float f
  | _ -> default

let float_ k fields default =
  match List.assoc_opt k fields with
  | Some (`Float f) -> f
  | Some (`Int i) -> float_of_int i
  | _ -> default

let bool_ k fields default =
  match List.assoc_opt k fields with Some (`Bool b) -> b | _ -> default

let list_ k fields =
  match List.assoc_opt k fields with Some (`List xs) -> xs | _ -> []

let book_to_json (b : book_info) : Yojson.Basic.t =
  `Assoc [
    ("hash", `String b.bi_hash);
    ("title", `String b.bi_title);
    ("author", `String b.bi_author);
  ]

let book_of_json (j : Yojson.Basic.t) : book_info =
  match j with
  | `Assoc f ->
      {
        bi_hash = str "hash" f "";
        bi_title = str "title" f "";
        bi_author = str "author" f "";
      }
  | _ -> empty_book

let highlight_to_json (h : highlight) : Yojson.Basic.t =
  `Assoc [
    ("chapter", `Int h.hl_chapter);
    ("start", `Int h.hl_start);
    ("end", `Int h.hl_end);
    ("color", `String h.hl_color);
    ("style", `String h.hl_style);
    ("text", `String h.hl_text);
  ]

let highlight_of_json (j : Yojson.Basic.t) : highlight option =
  match j with
  | `Assoc f ->
      let start = int "start" f 0 in
      let end_ = int "end" f 0 in
      if end_ <= start then None
      else
        Some {
          hl_chapter = int "chapter" f (-1);
          hl_start = start;
          hl_end = end_;
          hl_color = str "color" f "#FFE066";
          hl_style = str "style" f "highlight";
          hl_text = str "text" f "";
        }
  | _ -> None

let highlights_to_json (hs : highlight list) : Yojson.Basic.t =
  `List (List.map highlight_to_json hs)

let highlights_of_json (j : Yojson.Basic.t) : highlight list =
  match j with
  | `List xs -> List.filter_map highlight_of_json xs
  | _ -> []

let member_to_json (m : member) : Yojson.Basic.t =
  `Assoc [
    ("id", `String m.m_id);
    ("name", `String m.m_name);
    ("role", `String m.m_role);
    ("book_hash", `String m.m_book_hash);
    ("book_title", `String m.m_book_title);
  ]

let member_of_json (j : Yojson.Basic.t) : member option =
  match j with
  | `Assoc f ->
      let id = str "id" f "" in
      if id = "" then None
      else
        Some {
          m_id = id;
          m_name = str "name" f "";
          m_role = str "role" f "student";
          m_book_hash = str "book_hash" f "";
          m_book_title = str "book_title" f "";
        }
  | _ -> None

let members_to_json (ms : member list) : Yojson.Basic.t =
  `List (List.map member_to_json ms)

let members_of_json (j : Yojson.Basic.t) : member list =
  match j with
  | `List xs -> List.filter_map member_of_json xs
  | _ -> []

let chat_to_json (c : chat_message) : Yojson.Basic.t =
  `Assoc [
    ("id", `String c.c_id);
    ("from", `String c.c_from);
    ("role", `String c.c_role);
    ("text", `String c.c_text);
    ("page", `Int c.c_page);
    ("ts", `Float c.c_ts);
  ]

let chat_of_json (j : Yojson.Basic.t) : chat_message option =
  match j with
  | `Assoc f ->
      let text = str "text" f "" in
      if text = "" then None
      else
        Some {
          c_id = str "id" f "";
          c_from = str "from" f "";
          c_role = str "role" f "student";
          c_text = text;
          c_page = int "page" f 0;
          c_ts = float_ "ts" f 0.0;
        }
  | _ -> None

let hand_to_json (h : hand) : Yojson.Basic.t =
  `Assoc [
    ("id", `String h.hand_student_id);
    ("name", `String h.hand_student_name);
  ]

let hand_of_json (j : Yojson.Basic.t) : hand option =
  match j with
  | `Assoc f ->
      let id = str "id" f "" in
      if id = "" then None
      else Some { hand_student_id = id;
                  hand_student_name = str "name" f "" }
  | _ -> None

let hands_to_json (hs : hand list) : Yojson.Basic.t =
  `List (List.map hand_to_json hs)

let hands_of_json (j : Yojson.Basic.t) : hand list =
  match j with
  | `List xs -> List.filter_map hand_of_json xs
  | _ -> []

(* ── 测验题库 ── *)

let string_list_of_json (j : Yojson.Basic.t) : string list =
  match j with
  | `List xs ->
      List.filter_map (function `String s -> Some s | _ -> None) xs
  | `String s -> [s]
  | _ -> []

let answer_to_json (a : answer) : Yojson.Basic.t =
  match a with
  | A_single i -> `Int i
  | A_multiple xs -> `List (List.map (fun i -> `Int i) xs)
  | A_truefalse b -> `Bool b
  | A_fill s -> `String s

let answer_of_json (kind : question_kind) (j : Yojson.Basic.t) :
    answer option =
  match kind, j with
  | Q_single, `Int i -> Some (A_single i)
  | Q_single, `Float f -> Some (A_single (int_of_float f))
  | Q_multiple, `List xs ->
      let ints =
        List.filter_map
          (function `Int i -> Some i | `Float f -> Some (int_of_float f) | _ -> None)
          xs
      in
      Some (A_multiple ints)
  | Q_multiple, `Int i -> Some (A_multiple [i])
  | Q_truefalse, `Bool b -> Some (A_truefalse b)
  | Q_fill, `String s -> Some (A_fill s)
  | Q_fill, `Int i -> Some (A_fill (string_of_int i))
  | _ -> None

let question_kind_of_string_opt s =
  match String.lowercase_ascii (String.trim s) with
  | "single" | "radio" -> Some Q_single
  | "multiple" | "multi" | "checkbox" -> Some Q_multiple
  | "truefalse" | "true_false" | "boolean" | "judge" -> Some Q_truefalse
  | "fill" | "fillblank" | "fill_blank" | "text" -> Some Q_fill
  | _ -> None

let answer_tagged_to_json (ans : answer option) : Yojson.Basic.t =
  match ans with
  | None -> `Null
  | Some a ->
      let kind, value =
        match a with
        | A_single i -> "single", `Int i
        | A_multiple xs -> "multiple", `List (List.map (fun i -> `Int i) xs)
        | A_truefalse b -> "truefalse", `Bool b
        | A_fill s -> "fill", `String s
      in
      `Assoc [("kind", `String kind); ("value", value)]

let answer_tagged_of_json (j : Yojson.Basic.t) : answer option =
  match j with
  | `Null -> None
  | `Assoc f ->
      let kind = String.lowercase_ascii (str "kind" f "") in
      let value = match List.assoc_opt "value" f with Some v -> v | None -> `Null in
      (match question_kind_of_string_opt kind, value with
       | Some Q_single, `Int i -> Some (A_single i)
       | Some Q_multiple, `List xs ->
           Some (A_multiple
                   (List.filter_map
                      (function `Int i -> Some i | _ -> None) xs))
       | Some Q_truefalse, `Bool b -> Some (A_truefalse b)
       | Some Q_fill, `String s -> Some (A_fill s)
       | _ -> None)
  | _ -> None

let question_kind_to_string = function
  | Q_single -> "single"
  | Q_multiple -> "multiple"
  | Q_truefalse -> "truefalse"
  | Q_fill -> "fill"

let question_kind_of_string = function
  | "single" | "radio" -> Some Q_single
  | "multiple" | "multi" | "checkbox" -> Some Q_multiple
  | "truefalse" | "true_false" | "boolean" | "judge" -> Some Q_truefalse
  | "fill" | "fillblank" | "fill_blank" | "text" -> Some Q_fill
  | _ -> None

let question_to_json (q : question) : Yojson.Basic.t =
  let base = [
    ("id", `String q.q_id);
    ("kind", `String (question_kind_to_string q.q_kind));
    ("prompt", `String q.q_prompt);
    ("answer", answer_to_json q.q_answer);
  ] in
  let options =
    if q.q_options = [] then []
    else [("options", `List (List.map (fun s -> `String s) q.q_options))]
  in
  `Assoc (base @ options)

let parse_question (idx : int) (j : Yojson.Basic.t) :
    (question, string) result =
  match j with
  | `Assoc f ->
      let qid =
        let id = String.trim (str "id" f "") in
        if id = "" then Printf.sprintf "q%d" (idx + 1) else id
      in
      let kind_raw = String.lowercase_ascii (String.trim (str "kind" f "single")) in
      let prompt = str "prompt" f "" in
      let options =
        list_ "options" f
        |> List.filter_map (function `String s -> Some s | _ -> None)
      in
      (match question_kind_of_string kind_raw with
       | None -> Error ("unsupported question kind: " ^ kind_raw)
       | Some kind ->
           let answer_json =
             match List.assoc_opt "answer" f with
             | Some a -> a
             | None -> `Null
           in
           let answer_opt =
             match kind with
             | Q_fill ->
                 (match answer_json with
                  | `List xs ->
                      let vals =
                        List.filter_map
                          (function `String s -> Some s | _ -> None) xs
                      in
                      if vals = [] then None else Some (A_fill (List.hd vals))
                  | `String s -> Some (A_fill s)
                  | _ -> None)
             | _ -> answer_of_json kind answer_json
           in
           (match answer_opt with
            | None -> Error ("invalid answer for question " ^ qid)
            | Some answer ->
                let valid =
                  match kind, answer with
                  | (Q_single | Q_multiple), _ when options = [] ->
                      Error ("choice question missing options: " ^ qid)
                  | Q_single, A_single i ->
                      if i >= 0 && i < List.length options then Ok answer
                      else Error ("single answer out of range: " ^ qid)
                  | Q_multiple, A_multiple xs ->
                      if xs <> []
                         && List.for_all
                              (fun i -> i >= 0 && i < List.length options) xs
                      then Ok answer
                      else Error ("multiple answer out of range: " ^ qid)
                  | Q_truefalse, A_truefalse _ -> Ok answer
                  | Q_fill, A_fill _ -> Ok answer
                  | _ -> Error ("answer does not match question kind: " ^ qid)
                in
                (match valid with
                 | Error _ as e -> e
                 | Ok q_answer ->
                     Ok { q_id = qid; q_kind = kind; q_prompt = prompt;
                          q_options = options; q_answer })))
  | _ -> Error "question must be a JSON object"

let parse_quiz_json (json : Yojson.Basic.t) : (quiz, string) result =
  match json with
  | `Assoc f ->
      let title = String.trim (str "title" f "Quiz") in
      let quiz_title = if title = "" then "Quiz" else title in
      let quiz_id =
        let id = String.trim (str "id" f "") in
        if id <> "" then id
        else
          let base =
            quiz_title
            |> String.lowercase_ascii
            |> String.map (fun c ->
                 if (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') then c
                 else '_')
          in
          Printf.sprintf "%s_%d" base
            (int_of_float (Unix.gettimeofday () *. 1000.0) mod 1000000)
      in
      let time_limit = max 0 (int "time_limit" f 0) in
      let raws = list_ "questions" f in
      if raws = [] then Error "quiz has no questions"
      else
        let rec loop idx acc = function
          | [] -> Ok (List.rev acc)
          | j :: rest ->
              (match parse_question idx j with
               | Error _ as e -> e
               | Ok q -> loop (idx + 1) (q :: acc) rest)
        in
        (match loop 0 [] raws with
         | Error _ as e -> e
         | Ok quiz_questions ->
             Ok {
               quiz_id;
               quiz_title;
               quiz_time_limit = time_limit;
               quiz_questions;
             })
  | _ -> Error "quiz root must be a JSON object"

let parse_quiz_file (path : string) : (quiz, string) result =
  try
    if not (Sys.file_exists path) then Error ("quiz file not found: " ^ path)
    else
      parse_quiz_json (Yojson.Basic.from_file path)
  with exn -> Error ("cannot parse quiz JSON: " ^ Printexc.to_string exn)

let quiz_to_json (q : quiz) : Yojson.Basic.t =
  `Assoc [
    ("id", `String q.quiz_id);
    ("title", `String q.quiz_title);
    ("time_limit", `Int q.quiz_time_limit);
    ("questions", `List (List.map question_to_json q.quiz_questions));
  ]

let quiz_of_json (j : Yojson.Basic.t) : quiz option =
  match parse_quiz_json j with
  | Ok q -> Some q
  | Error _ -> None

let normalize_fill (s : string) : string =
  String.trim s |> String.lowercase_ascii

let grade_question (q : question) (ans : answer option) : bool =
  match q.q_answer, ans with
  | _, None -> false
  | A_single e, Some (A_single a) -> e = a
  | A_multiple e, Some (A_multiple a) ->
      List.sort_uniq compare e = List.sort_uniq compare a
  | A_truefalse e, Some (A_truefalse a) -> e = a
  | A_fill e, Some (A_fill a) -> normalize_fill e = normalize_fill a
  | _ -> false

(** 返回逐题正误列表与得分 *)
let grade_quiz (q : quiz) (answers : answer option list) : bool list * int =
  let results =
    List.mapi (fun i (question : question) ->
      let ans = List.nth_opt answers i |> Option.join in
      grade_question question ans) q.quiz_questions
  in
  let score = List.fold_left (fun acc b -> if b then acc + 1 else acc) 0 results in
  (results, score)

(* 按测验计算统计：answers 为每位学生的完整答案数组 *)
let compute_quiz_stats ~(total_students : int) (q : quiz)
    (submissions : answer option list list) :
    question_stat list * float =
  let questions = q.quiz_questions in
  let nsub = List.length submissions in
  let question_stats =
    List.mapi (fun qi (question : question) ->
      let correct = ref 0 in
      let answered = ref 0 in
      let option_counts =
        match question.q_kind with
        | Q_single | Q_multiple ->
            Some (Array.make (List.length question.q_options) 0)
        | Q_truefalse -> Some (Array.make 2 0)
        | Q_fill -> None
      in
      List.iter (fun answers ->
        let ans = List.nth_opt answers qi |> Option.join in
        (match ans with
         | None -> ()
         | Some a ->
             incr answered;
             if grade_question question (Some a) then incr correct;
             (match option_counts, a with
              | Some counts, A_single i when i >= 0 && i < Array.length counts ->
                  counts.(i) <- counts.(i) + 1
              | Some counts, A_multiple xs ->
                  List.iter (fun i ->
                    if i >= 0 && i < Array.length counts then
                      counts.(i) <- counts.(i) + 1) xs
              | Some counts, A_truefalse b when Array.length counts >= 2 ->
                  let idx = if b then 1 else 0 in
                  counts.(idx) <- counts.(idx) + 1
              | _ -> ()))
      ) submissions;
      {
        qs_id = question.q_id;
        qs_prompt = question.q_prompt;
        qs_correct = !correct;
        qs_answered = !answered;
        qs_option_counts =
          Option.map (fun a -> Array.to_list a) option_counts;
      }) questions
  in
  let avg =
    if nsub = 0 || questions = [] then 0.0
    else
      let total_score =
        List.fold_left (fun acc answers ->
          let _, score = grade_quiz q answers in
          acc + score) 0 submissions
      in
      float_of_int total_score /. float_of_int nsub
  in
  ignore total_students;
  (question_stats, avg)

(* ── 消息编解码 ── *)

let msg_base mtype fields =
  `Assoc (("v", `Int 1) :: ("type", `String mtype) :: fields)

let message_to_json (m : message) : Yojson.Basic.t =
  match m with
  | Hello h ->
      msg_base "hello" [
        ("name", `String h.h_name);
        ("student_id", `String h.h_student_id);
        ("room", `String h.h_room);
        ("book", book_to_json h.h_book);
      ]
  | Welcome w ->
      msg_base "welcome" [
        ("teacher", `String w.w_teacher);
        ("room", `String w.w_room);
        ("page", `Int w.w_page);
        ("total_pages", `Int w.w_total_pages);
        ("book", book_to_json w.w_book);
        ("locked", `Bool w.w_locked);
        ("members", members_to_json w.w_members);
        ("highlights", highlights_to_json w.w_highlights);
      ]
  | Participants ms ->
      msg_base "participants" [("members", members_to_json ms)]
  | Beacon b ->
      msg_base "beacon" [
        ("page", `Int b.b_page);
        ("total_pages", `Int b.b_total_pages);
        ("book", book_to_json b.b_book);
        ("locked", `Bool b.b_locked);
        ("highlights", highlights_to_json b.b_highlights);
      ]
  | Chat c -> msg_base "chat" [("message", chat_to_json c)]
  | Quiz_start q -> msg_base "quiz_start" [("quiz", quiz_to_json q)]
  | Quiz_answer a ->
      msg_base "quiz_answer" [
        ("student_id", `String a.qa_student_id);
        ("student_name", `String a.qa_student_name);
        ("quiz_id", `String a.qa_quiz_id);
        ("answers", `List (List.map answer_tagged_to_json a.qa_answers));
        ("score", `Int a.qa_score);
        ("total", `Int a.qa_total);
      ]
  | Quiz_stats s ->
      let stat_json (qs : question_stat) =
        let base = [
          ("id", `String qs.qs_id);
          ("prompt", `String qs.qs_prompt);
          ("correct", `Int qs.qs_correct);
          ("answered", `Int qs.qs_answered);
        ] in
        match qs.qs_option_counts with
        | None -> `Assoc base
        | Some counts ->
            `Assoc (base @ [
              ("option_counts",
               `List (List.map (fun n -> `Int n) counts));
            ])
      in
      msg_base "quiz_stats" [
        ("quiz_id", `String s.qst_quiz_id);
        ("total_students", `Int s.qst_total_students);
        ("submissions", `Int s.qst_submissions);
        ("average", `Float s.qst_average);
        ("per_question", `List (List.map stat_json s.qst_per_question));
      ]
  | Quiz_end e -> msg_base "quiz_end" [("quiz_id", `String e.qe_quiz_id)]
  | Hand_raise h -> msg_base "hand" [("up", `Bool h.hr_up)]
  | Hands hs -> msg_base "hands" [("hands", hands_to_json hs)]
  | Error_msg msg -> msg_base "error" [("message", `String msg)]
  | Leave -> msg_base "leave" []
  | Ping -> msg_base "ping" []
  | Pong -> msg_base "pong" []

let question_stat_of_json (j : Yojson.Basic.t) : question_stat option =
  match j with
  | `Assoc f ->
      Some {
        qs_id = str "id" f "";
        qs_prompt = str "prompt" f "";
        qs_correct = int "correct" f 0;
        qs_answered = int "answered" f 0;
        qs_option_counts =
          (match List.assoc_opt "option_counts" f with
           | Some (`List xs) ->
               Some (List.filter_map
                       (function `Int i -> Some i | _ -> None) xs)
           | _ -> None);
      }
  | _ -> None

let message_of_json (j : Yojson.Basic.t) : (message, string) result =
  match j with
  | `Assoc fields ->
      let mtype = str "type" fields "" in
      let v = int "v" fields 1 in
      if v <> 1 then Error (Printf.sprintf "unsupported protocol version %d" v)
      else
        (match mtype with
         | "hello" ->
             let name = str "name" fields "" in
             let room = normalize_room_code (str "room" fields "") in
             if String.trim name = "" then Error "hello missing name"
             else
               Ok (Hello {
                 h_name = name;
                 h_student_id = str "student_id" fields "";
                 h_room = room;
                 h_book = book_of_json
                     (match List.assoc_opt "book" fields with
                      | Some j -> j | None -> `Null);
               })
         | "welcome" ->
             Ok (Welcome {
               w_teacher = str "teacher" fields "";
               w_room = normalize_room_code (str "room" fields "");
               w_page = int "page" fields 0;
               w_total_pages = int "total_pages" fields 0;
               w_book = book_of_json
                   (match List.assoc_opt "book" fields with
                    | Some j -> j | None -> `Null);
               w_locked = bool_ "locked" fields false;
               w_members = members_of_json
                   (match List.assoc_opt "members" fields with
                    | Some j -> j | None -> `List []);
               w_highlights = highlights_of_json
                   (match List.assoc_opt "highlights" fields with
                    | Some j -> j | None -> `List []);
             })
         | "participants" ->
             Ok (Participants
                   (members_of_json
                      (match List.assoc_opt "members" fields with
                       | Some j -> j | None -> `List [])))
         | "beacon" ->
             Ok (Beacon {
               b_page = int "page" fields 0;
               b_total_pages = int "total_pages" fields 0;
               b_book = book_of_json
                   (match List.assoc_opt "book" fields with
                    | Some j -> j | None -> `Null);
               b_locked = bool_ "locked" fields false;
               b_highlights = highlights_of_json
                   (match List.assoc_opt "highlights" fields with
                    | Some j -> j | None -> `List []);
             })
         | "chat" ->
             (match List.assoc_opt "message" fields with
              | Some j ->
                  (match chat_of_json j with
                   | Some c -> Ok (Chat c)
                   | None -> Error "chat message missing text")
              | None ->
                  (match chat_of_json (`Assoc fields) with
                   | Some c -> Ok (Chat c)
                   | None -> Error "chat message missing text"))
         | "quiz_start" ->
             (match List.assoc_opt "quiz" fields with
              | Some j ->
                  (match quiz_of_json j with
                   | Some q -> Ok (Quiz_start q)
                   | None -> Error "invalid quiz payload")
              | None -> Error "quiz_start missing quiz")
         | "quiz_answer" ->
             Ok (Quiz_answer {
               qa_student_id = str "student_id" fields "";
               qa_student_name = str "student_name" fields "";
               qa_quiz_id = str "quiz_id" fields "";
               qa_answers =
                 list_ "answers" fields |> List.map answer_tagged_of_json;
               qa_score = int "score" fields 0;
               qa_total = int "total" fields 0;
             })
         | "quiz_stats" ->
             Ok (Quiz_stats {
               qst_quiz_id = str "quiz_id" fields "";
               qst_total_students = int "total_students" fields 0;
               qst_submissions = int "submissions" fields 0;
               qst_average = float_ "average" fields 0.0;
               qst_per_question =
                 list_ "per_question" fields
                 |> List.filter_map question_stat_of_json;
             })
         | "quiz_end" ->
             Ok (Quiz_end { qe_quiz_id = str "quiz_id" fields "" })
         | "hand" ->
             Ok (Hand_raise { hr_up = bool_ "up" fields true })
         | "hands" ->
             Ok (Hands (hands_of_json
                          (match List.assoc_opt "hands" fields with
                           | Some j -> j | None -> `List [])))
         | "error" -> Ok (Error_msg (str "message" fields ""))
         | "leave" -> Ok Leave
         | "ping" -> Ok Ping
         | "pong" -> Ok Pong
         | _ -> Error ("unknown message type: " ^ mtype))
  | _ -> Error "message root must be a JSON object"

(** 兼容旧调用：直接解码消息 JSON *)
let decode_quiz_answer (_q : quiz option) (j : Yojson.Basic.t) :
    (message, string) result =
  message_of_json j
