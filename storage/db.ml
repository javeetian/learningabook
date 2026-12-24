(** 数据库句柄 *)
type t = Sqlite3.db

(** 忽略 Sqlite3 返回码的辅助函数 *)
let _exec db sql = Sqlite3.exec db sql ~cb:(fun _ _ -> ())
let _bind stmt idx data = ignore (Sqlite3.bind stmt idx data)
let _step stmt = ignore (Sqlite3.step stmt)
let _finalize stmt = ignore (Sqlite3.finalize stmt)

(** 读取表的列名，用于轻量迁移（SQLite 的 ADD COLUMN 没有 IF NOT EXISTS） *)
let table_columns (db : t) (table : string) : string list =
  let stmt = Sqlite3.prepare db (Printf.sprintf "PRAGMA table_info(%s)" table) in
  let cols = ref [] in
  let rec loop () =
    match Sqlite3.step stmt with
    | Sqlite3.Rc.ROW ->
        (match Sqlite3.column stmt 1 with
         | Sqlite3.Data.TEXT s -> cols := s :: !cols
         | _ -> ());
        loop ()
    | _ -> ()
  in
  loop ();
  _finalize stmt;
  !cols

let ensure_column (db : t) (table : string) (column : string) (decl : string) : unit =
  if not (List.mem column (table_columns db table)) then
    ignore (_exec db (Printf.sprintf "ALTER TABLE %s ADD COLUMN %s %s" table column decl))

(** 初始化数据库及表结构 *)
let init (db_path : string) : t =
  let db = Sqlite3.db_open db_path in

  (* 多窗口（多进程）共用同一数据库时，等待写锁而不是立即报 SQLITE_BUSY *)
  Sqlite3.busy_timeout db 5000;

  (* 启用 WAL 模式提升并发读性能；NORMAL 同步级别在 WAL 下安全且避免每次提交 fsync *)
  ignore (_exec db "PRAGMA journal_mode=WAL;");
  ignore (_exec db "PRAGMA synchronous=NORMAL;");

  (* 建表 *)
  let schema = {sql|
    CREATE TABLE IF NOT EXISTS books (
      id          TEXT PRIMARY KEY,
      title       TEXT NOT NULL,
      author      TEXT DEFAULT '',
      file_path   TEXT NOT NULL,
      total_pages INTEGER DEFAULT 0,
      last_page   INTEGER DEFAULT 1,
      added_at    TEXT DEFAULT (datetime('now'))
    );

    CREATE TABLE IF NOT EXISTS highlights (
      id          INTEGER PRIMARY KEY AUTOINCREMENT,
      book_id     TEXT NOT NULL REFERENCES books(id) ON DELETE CASCADE,
      page        INTEGER NOT NULL,
      chapter_index INTEGER NOT NULL DEFAULT -1,
      start_offset INTEGER NOT NULL,
      end_offset   INTEGER NOT NULL,
      text        TEXT NOT NULL,
      color       TEXT DEFAULT '#FFFF00',
      style       TEXT DEFAULT 'highlight',
      created_at  TEXT DEFAULT (datetime('now'))
    );

    CREATE TABLE IF NOT EXISTS notes (
      id          INTEGER PRIMARY KEY AUTOINCREMENT,
      book_id     TEXT NOT NULL REFERENCES books(id) ON DELETE CASCADE,
      page        INTEGER NOT NULL,
      chapter_index INTEGER NOT NULL DEFAULT -1,
      char_offset   INTEGER NOT NULL DEFAULT -1,
      char_end_offset INTEGER NOT NULL DEFAULT -1,
      highlight_id INTEGER REFERENCES highlights(id) ON DELETE SET NULL,
      content     TEXT NOT NULL,
      region_x0   REAL NOT NULL DEFAULT -1,
      region_y0   REAL NOT NULL DEFAULT -1,
      region_x1   REAL NOT NULL DEFAULT -1,
      region_y1   REAL NOT NULL DEFAULT -1,
      region_color TEXT NOT NULL DEFAULT '',
      created_at  TEXT DEFAULT (datetime('now')),
      updated_at  TEXT DEFAULT (datetime('now'))
    );

    CREATE TABLE IF NOT EXISTS bookmarks (
      id          INTEGER PRIMARY KEY AUTOINCREMENT,
      book_id     TEXT NOT NULL REFERENCES books(id) ON DELETE CASCADE,
      page        INTEGER NOT NULL,
      chapter_index INTEGER NOT NULL DEFAULT -1,
      char_offset   INTEGER NOT NULL DEFAULT -1,
      label       TEXT DEFAULT '',
      created_at  TEXT DEFAULT (datetime('now'))
    );

    CREATE TABLE IF NOT EXISTS settings (
      key   TEXT PRIMARY KEY,
      value TEXT NOT NULL
    );

    CREATE TABLE IF NOT EXISTS annotations (
      id          INTEGER PRIMARY KEY AUTOINCREMENT,
      book_id     TEXT NOT NULL,
      page_index  INTEGER NOT NULL,
      kind        TEXT NOT NULL,
      color       TEXT NOT NULL DEFAULT '#E53935',
      width       REAL NOT NULL DEFAULT 0.004,
      data        TEXT NOT NULL,
      created_at  TEXT DEFAULT (datetime('now'))
    );

    CREATE TABLE IF NOT EXISTS translation_history (
      id          INTEGER PRIMARY KEY AUTOINCREMENT,
      book_id     TEXT NOT NULL DEFAULT '',
      source_text TEXT NOT NULL,
      translated_text TEXT NOT NULL,
      detected_lang TEXT NOT NULL DEFAULT '',
      target_lang TEXT NOT NULL DEFAULT '',
      provider    TEXT NOT NULL DEFAULT '',
      created_at  TEXT DEFAULT (datetime('now','localtime'))
    );

    CREATE INDEX IF NOT EXISTS idx_highlights_book_page
      ON highlights(book_id, page);
    CREATE INDEX IF NOT EXISTS idx_notes_book_page
      ON notes(book_id, page);
    CREATE INDEX IF NOT EXISTS idx_bookmarks_book
      ON bookmarks(book_id);
    CREATE INDEX IF NOT EXISTS idx_translation_history_id
      ON translation_history(id);
    CREATE INDEX IF NOT EXISTS idx_annotations_book_page
      ON annotations(book_id, page_index);
  |sql} in

  ignore (_exec db schema);

  (* 轻量迁移：旧版 notes 表没有稳定锚点列，补上默认值 -1 *)
  ensure_column db "notes" "chapter_index" "INTEGER NOT NULL DEFAULT -1";
  ensure_column db "notes" "char_offset" "INTEGER NOT NULL DEFAULT -1";
  ensure_column db "notes" "char_end_offset" "INTEGER NOT NULL DEFAULT -1";
  ensure_column db "notes" "region_x0" "REAL NOT NULL DEFAULT -1";
  ensure_column db "notes" "region_y0" "REAL NOT NULL DEFAULT -1";
  ensure_column db "notes" "region_x1" "REAL NOT NULL DEFAULT -1";
  ensure_column db "notes" "region_y1" "REAL NOT NULL DEFAULT -1";
  ensure_column db "notes" "region_color" "TEXT NOT NULL DEFAULT ''";
  ensure_column db "highlights" "chapter_index" "INTEGER NOT NULL DEFAULT -1";
  ensure_column db "highlights" "style" "TEXT DEFAULT 'highlight'";
  ensure_column db "bookmarks" "chapter_index" "INTEGER NOT NULL DEFAULT -1";
  ensure_column db "bookmarks" "char_offset" "INTEGER NOT NULL DEFAULT -1";

  db

(** 打开/保存书籍记录 *)
let upsert_book (db : t) (book : Plugin_intf.book_handle) : unit =
  let sql = {sql|
    INSERT INTO books (id, title, author, file_path, total_pages)
    VALUES (?, ?, ?, ?, ?)
    ON CONFLICT(id) DO UPDATE SET
      title=excluded.title, author=excluded.author,
      file_path=excluded.file_path, total_pages=excluded.total_pages
  |sql} in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.TEXT book.Plugin_intf.id);
  _bind stmt 2 (Sqlite3.Data.TEXT book.title);
  _bind stmt 3 (Sqlite3.Data.TEXT book.author);
  _bind stmt 4 (Sqlite3.Data.TEXT book.file_path);
  _bind stmt 5 (Sqlite3.Data.INT (Int64.of_int book.total_pages));
  _step stmt;
  _finalize stmt

(** 更新阅读进度 *)
let save_progress (db : t) (book_id : string) (page : int) : unit =
  let sql = "UPDATE books SET last_page = ? WHERE id = ?" in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.INT (Int64.of_int page));
  _bind stmt 2 (Sqlite3.Data.TEXT book_id);
  _step stmt;
  _finalize stmt

(** 获取上次阅读进度 *)
let get_progress (db : t) (book_id : string) : int =
  let sql = "SELECT last_page FROM books WHERE id = ?" in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.TEXT book_id);
  let result = ref 1 in
  (match Sqlite3.step stmt with
   | Sqlite3.Rc.ROW ->
       (match Sqlite3.column stmt 0 with
        | Sqlite3.Data.INT n -> result := Int64.to_int n
        | _ -> ())
   | _ -> ());
  _finalize stmt;
  !result

(** ── 高亮操作 ── *)

type highlight = {
  h_id : int;
  h_book_id : string;
  h_page : int;
  h_chapter_index : int;
  h_start_offset : int;
  h_end_offset : int;
  h_text : string;
  h_color : string;
  h_style : string;       (* highlight / underline / strikethrough *)
  h_created_at : string;
}

let read_highlight_row (stmt : Sqlite3.stmt) : highlight =
  let h_id = Int64.to_int (match Sqlite3.column stmt 0 with Sqlite3.Data.INT n -> n | _ -> 0L) in
  let h_book_id = match Sqlite3.column stmt 1 with Sqlite3.Data.TEXT s -> s | _ -> "" in
  let h_page = Int64.to_int (match Sqlite3.column stmt 2 with Sqlite3.Data.INT n -> n | _ -> 0L) in
  let h_chapter_index = Int64.to_int (match Sqlite3.column stmt 3 with Sqlite3.Data.INT n -> n | _ -> -1L) in
  let h_start_offset = Int64.to_int (match Sqlite3.column stmt 4 with Sqlite3.Data.INT n -> n | _ -> 0L) in
  let h_end_offset = Int64.to_int (match Sqlite3.column stmt 5 with Sqlite3.Data.INT n -> n | _ -> 0L) in
  let h_text = match Sqlite3.column stmt 6 with Sqlite3.Data.TEXT s -> s | _ -> "" in
  let h_color = match Sqlite3.column stmt 7 with Sqlite3.Data.TEXT s -> s | _ -> "#FFFF00" in
  let h_style = match Sqlite3.column stmt 8 with Sqlite3.Data.TEXT s when s <> "" -> s | _ -> "highlight" in
  let h_created_at = match Sqlite3.column stmt 9 with Sqlite3.Data.TEXT s -> s | _ -> "" in
  { h_id; h_book_id; h_page; h_chapter_index; h_start_offset; h_end_offset;
    h_text; h_color; h_style; h_created_at }

let highlight_select_columns =
  "id, book_id, page, chapter_index, start_offset, end_offset, \
   text, color, style, created_at"

let add_highlight ?(chapter_index = -1) ?(style = "highlight")
                  (db : t) (book_id : string) (page : int)
                  (start_off : int) (end_off : int)
                  (text : string) (color : string) : int =
  let sql = {sql|
    INSERT INTO highlights
      (book_id, page, chapter_index, start_offset, end_offset, text, color, style)
    VALUES (?, ?, ?, ?, ?, ?, ?, ?)
  |sql} in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.TEXT book_id);
  _bind stmt 2 (Sqlite3.Data.INT (Int64.of_int page));
  _bind stmt 3 (Sqlite3.Data.INT (Int64.of_int chapter_index));
  _bind stmt 4 (Sqlite3.Data.INT (Int64.of_int start_off));
  _bind stmt 5 (Sqlite3.Data.INT (Int64.of_int end_off));
  _bind stmt 6 (Sqlite3.Data.TEXT text);
  _bind stmt 7 (Sqlite3.Data.TEXT color);
  _bind stmt 8 (Sqlite3.Data.TEXT style);
  _step stmt;
  _finalize stmt;
  Int64.to_int (Sqlite3.last_insert_rowid db)

let update_highlight_color (db : t) (highlight_id : int) (color : string) : unit =
  let sql = "UPDATE highlights SET color = ? WHERE id = ?" in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.TEXT color);
  _bind stmt 2 (Sqlite3.Data.INT (Int64.of_int highlight_id));
  _step stmt;
  _finalize stmt

let update_highlight_style (db : t) (highlight_id : int) (style : string) : unit =
  let sql = "UPDATE highlights SET style = ? WHERE id = ?" in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.TEXT style);
  _bind stmt 2 (Sqlite3.Data.INT (Int64.of_int highlight_id));
  _step stmt;
  _finalize stmt

let get_highlights_for_page (db : t) (book_id : string) (page : int) : highlight list =
  let sql = Printf.sprintf
      "SELECT %s FROM highlights WHERE book_id = ? AND page = ? ORDER BY start_offset"
      highlight_select_columns in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.TEXT book_id);
  _bind stmt 2 (Sqlite3.Data.INT (Int64.of_int page));
  let results = ref [] in
  let rec loop () =
    match Sqlite3.step stmt with
    | Sqlite3.Rc.ROW -> results := read_highlight_row stmt :: !results; loop ()
    | _ -> ()
  in
  loop ();
  _finalize stmt;
  List.rev !results

(** 按章节/偏移顺序读取一本书的全部高亮 *)
let get_highlights_for_book (db : t) (book_id : string) : highlight list =
  let sql = Printf.sprintf
      "SELECT %s FROM highlights WHERE book_id = ? \
       ORDER BY chapter_index, start_offset"
      highlight_select_columns in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.TEXT book_id);
  let results = ref [] in
  let rec loop () =
    match Sqlite3.step stmt with
    | Sqlite3.Rc.ROW -> results := read_highlight_row stmt :: !results; loop ()
    | _ -> ()
  in
  loop ();
  _finalize stmt;
  List.rev !results

let remove_highlight (db : t) (highlight_id : int) : unit =
  let sql = "DELETE FROM highlights WHERE id = ?" in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.INT (Int64.of_int highlight_id));
  _step stmt;
  _finalize stmt

(** ── 笔记操作 ── *)

type note = {
  n_id : int;
  n_book_id : string;
  n_page : int;
  n_chapter_index : int;  (* stable anchor: chapter index; -1 = legacy *)
  n_char_offset : int;    (* stable anchor: byte offset in chapter; -1 = legacy *)
  n_char_end_offset : int; (* selected text end; -1 = page-level note *)
  n_highlight_id : int option;
  n_content : string;
  (* 固定版式区域批注：归一化未旋转页面坐标 [0,1]；非区域笔记为 -1 *)
  n_region_x0 : float;
  n_region_y0 : float;
  n_region_x1 : float;
  n_region_y1 : float;
  n_region_color : string;
  n_created_at : string;
  n_updated_at : string;
}

let add_note ?(chapter_index = -1) ?(char_offset = -1) ?(char_end_offset = -1)
             (db : t) (book_id : string) (page : int)
             (highlight_id : int option) (content : string) : int =
  let sql = {sql|
    INSERT INTO notes
      (book_id, page, chapter_index, char_offset, char_end_offset, highlight_id, content)
    VALUES (?, ?, ?, ?, ?, ?, ?)
  |sql} in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.TEXT book_id);
  _bind stmt 2 (Sqlite3.Data.INT (Int64.of_int page));
  _bind stmt 3 (Sqlite3.Data.INT (Int64.of_int chapter_index));
  _bind stmt 4 (Sqlite3.Data.INT (Int64.of_int char_offset));
  _bind stmt 5 (Sqlite3.Data.INT (Int64.of_int char_end_offset));
  (match highlight_id with
   | Some hid -> _bind stmt 6 (Sqlite3.Data.INT (Int64.of_int hid))
   | None -> _bind stmt 6 Sqlite3.Data.NULL);
  _bind stmt 7 (Sqlite3.Data.TEXT content);
  _step stmt;
  _finalize stmt;
  Int64.to_int (Sqlite3.last_insert_rowid db)

let read_note_row (stmt : Sqlite3.stmt) : note =
  let n_id = Int64.to_int (match Sqlite3.column stmt 0 with Sqlite3.Data.INT n -> n | _ -> 0L) in
  let n_book_id = match Sqlite3.column stmt 1 with Sqlite3.Data.TEXT s -> s | _ -> "" in
  let n_page = Int64.to_int (match Sqlite3.column stmt 2 with Sqlite3.Data.INT n -> n | _ -> 0L) in
  let n_chapter_index = Int64.to_int (match Sqlite3.column stmt 3 with Sqlite3.Data.INT n -> n | _ -> -1L) in
  let n_char_offset = Int64.to_int (match Sqlite3.column stmt 4 with Sqlite3.Data.INT n -> n | _ -> -1L) in
  let n_char_end_offset = Int64.to_int (match Sqlite3.column stmt 5 with Sqlite3.Data.INT n -> n | _ -> -1L) in
  let n_highlight_id = match Sqlite3.column stmt 6 with
                       | Sqlite3.Data.INT n -> Some (Int64.to_int n)
                       | _ -> None in
  let n_content = match Sqlite3.column stmt 7 with Sqlite3.Data.TEXT s -> s | _ -> "" in
  let n_created_at = match Sqlite3.column stmt 8 with Sqlite3.Data.TEXT s -> s | _ -> "" in
  let n_updated_at = match Sqlite3.column stmt 9 with Sqlite3.Data.TEXT s -> s | _ -> "" in
  let read_real idx =
    match Sqlite3.column stmt idx with
    | Sqlite3.Data.FLOAT f -> f
    | Sqlite3.Data.INT n -> Int64.to_float n
    | _ -> -1.0
  in
  let n_region_x0 = read_real 10 in
  let n_region_y0 = read_real 11 in
  let n_region_x1 = read_real 12 in
  let n_region_y1 = read_real 13 in
  let n_region_color = match Sqlite3.column stmt 14 with Sqlite3.Data.TEXT s -> s | _ -> "" in
  { n_id; n_book_id; n_page; n_chapter_index; n_char_offset;
    n_char_end_offset; n_highlight_id; n_content;
    n_region_x0; n_region_y0; n_region_x1; n_region_y1; n_region_color;
    n_created_at; n_updated_at }

let note_select_columns =
  "id, book_id, page, chapter_index, char_offset, char_end_offset, \
   highlight_id, content, created_at, updated_at, \
   region_x0, region_y0, region_x1, region_y1, region_color"

(** 新增固定版式区域笔记：锚定到页索引与归一化矩形区域 *)
let add_region_note (db : t) (book_id : string) (page : int)
    (chapter_index : int) (x0 : float) (y0 : float) (x1 : float) (y1 : float)
    (color : string) (content : string) : int =
  let sql = {sql|
    INSERT INTO notes
      (book_id, page, chapter_index, char_offset, char_end_offset,
       highlight_id, content, region_x0, region_y0, region_x1, region_y1,
       region_color)
    VALUES (?, ?, ?, 0, 0, NULL, ?, ?, ?, ?, ?, ?)
  |sql} in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.TEXT book_id);
  _bind stmt 2 (Sqlite3.Data.INT (Int64.of_int page));
  _bind stmt 3 (Sqlite3.Data.INT (Int64.of_int chapter_index));
  _bind stmt 4 (Sqlite3.Data.TEXT content);
  _bind stmt 5 (Sqlite3.Data.FLOAT x0);
  _bind stmt 6 (Sqlite3.Data.FLOAT y0);
  _bind stmt 7 (Sqlite3.Data.FLOAT x1);
  _bind stmt 8 (Sqlite3.Data.FLOAT y1);
  _bind stmt 9 (Sqlite3.Data.TEXT color);
  _step stmt;
  _finalize stmt;
  Int64.to_int (Sqlite3.last_insert_rowid db)

let get_notes_for_page (db : t) (book_id : string) (page : int) : note list =
  let sql = Printf.sprintf
      "SELECT %s FROM notes WHERE book_id = ? AND page = ? ORDER BY created_at DESC"
      note_select_columns in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.TEXT book_id);
  _bind stmt 2 (Sqlite3.Data.INT (Int64.of_int page));
  let results = ref [] in
  let rec loop () =
    match Sqlite3.step stmt with
    | Sqlite3.Rc.ROW -> results := read_note_row stmt :: !results; loop ()
    | _ -> ()
  in
  loop ();
  _finalize stmt;
  List.rev !results

(** 按锚点顺序读取一本书的全部笔记（用于按当前分页筛选当前页） *)
let get_notes_for_book (db : t) (book_id : string) : note list =
  let sql = Printf.sprintf
      "SELECT %s FROM notes WHERE book_id = ? \
       ORDER BY chapter_index, char_offset, created_at"
      note_select_columns in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.TEXT book_id);
  let results = ref [] in
  let rec loop () =
    match Sqlite3.step stmt with
    | Sqlite3.Rc.ROW -> results := read_note_row stmt :: !results; loop ()
    | _ -> ()
  in
  loop ();
  _finalize stmt;
  List.rev !results

(** 旧笔记回填稳定锚点 *)
let update_note_anchor (db : t) (note_id : int)
                       (chapter_index : int) (char_offset : int) : unit =
  let sql = "UPDATE notes SET chapter_index = ?, char_offset = ? WHERE id = ?" in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.INT (Int64.of_int chapter_index));
  _bind stmt 2 (Sqlite3.Data.INT (Int64.of_int char_offset));
  _bind stmt 3 (Sqlite3.Data.INT (Int64.of_int note_id));
  _step stmt;
  _finalize stmt

let update_note (db : t) (note_id : int) (content : string) : unit =
  let sql = "UPDATE notes SET content = ?, updated_at = datetime('now') WHERE id = ?" in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.TEXT content);
  _bind stmt 2 (Sqlite3.Data.INT (Int64.of_int note_id));
  _step stmt;
  _finalize stmt

(** 更新区域批注的归一化矩形坐标（移动/缩放） *)
let update_note_region (db : t) (note_id : int)
    (x0 : float) (y0 : float) (x1 : float) (y1 : float) : unit =
  let sql =
    "UPDATE notes SET region_x0 = ?, region_y0 = ?, region_x1 = ?, \
     region_y1 = ?, updated_at = datetime('now') WHERE id = ?" in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.FLOAT x0);
  _bind stmt 2 (Sqlite3.Data.FLOAT y0);
  _bind stmt 3 (Sqlite3.Data.FLOAT x1);
  _bind stmt 4 (Sqlite3.Data.FLOAT y1);
  _bind stmt 5 (Sqlite3.Data.INT (Int64.of_int note_id));
  _step stmt;
  _finalize stmt

(** 更新区域批注颜色（#RRGGBB） *)
let update_note_region_color (db : t) (note_id : int) (color : string) : unit =
  let sql =
    "UPDATE notes SET region_color = ?, updated_at = datetime('now') WHERE id = ?" in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.TEXT color);
  _bind stmt 2 (Sqlite3.Data.INT (Int64.of_int note_id));
  _step stmt;
  _finalize stmt

let delete_note (db : t) (note_id : int) : unit =
  let sql = "DELETE FROM notes WHERE id = ?" in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.INT (Int64.of_int note_id));
  _step stmt;
  _finalize stmt

(** ── 书签操作 ── *)

(** 书签记录：page 为添加时的页码显示快照，chapter_index/char_offset
    为稳定锚点（固定版式 chapter_index 为页索引、char_offset 为 0） *)
type bookmark = {
  bm_id : int;
  bm_book_id : string;
  bm_page : int;
  bm_chapter_index : int;
  bm_char_offset : int;
  bm_label : string;
  bm_created_at : string;
}

let bookmark_select_columns =
  "id, book_id, page, chapter_index, char_offset, label, created_at"

let read_bookmark_row (stmt : Sqlite3.stmt) : bookmark =
  let bm_id = Int64.to_int (match Sqlite3.column stmt 0 with Sqlite3.Data.INT n -> n | _ -> 0L) in
  let bm_book_id = match Sqlite3.column stmt 1 with Sqlite3.Data.TEXT s -> s | _ -> "" in
  let bm_page = Int64.to_int (match Sqlite3.column stmt 2 with Sqlite3.Data.INT n -> n | _ -> 1L) in
  let bm_chapter_index = Int64.to_int (match Sqlite3.column stmt 3 with Sqlite3.Data.INT n -> n | _ -> -1L) in
  let bm_char_offset = Int64.to_int (match Sqlite3.column stmt 4 with Sqlite3.Data.INT n -> n | _ -> -1L) in
  let bm_label = match Sqlite3.column stmt 5 with Sqlite3.Data.TEXT s -> s | _ -> "" in
  let bm_created_at = match Sqlite3.column stmt 6 with Sqlite3.Data.TEXT s -> s | _ -> "" in
  { bm_id; bm_book_id; bm_page; bm_chapter_index; bm_char_offset;
    bm_label; bm_created_at }

let add_bookmark ?(chapter_index = -1) ?(char_offset = -1)
    (db : t) (book_id : string) (page : int) (label : string) : unit =
  let sql = "INSERT INTO bookmarks (book_id, page, chapter_index, char_offset, label) \
             VALUES (?, ?, ?, ?, ?)" in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.TEXT book_id);
  _bind stmt 2 (Sqlite3.Data.INT (Int64.of_int page));
  _bind stmt 3 (Sqlite3.Data.INT (Int64.of_int chapter_index));
  _bind stmt 4 (Sqlite3.Data.INT (Int64.of_int char_offset));
  _bind stmt 5 (Sqlite3.Data.TEXT label);
  _step stmt;
  _finalize stmt

let get_bookmarks (db : t) (book_id : string) : (int * string * string) list =
  let sql = "SELECT page, label, created_at FROM bookmarks WHERE book_id = ? ORDER BY page" in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.TEXT book_id);
  let results = ref [] in
  let rec loop () =
    match Sqlite3.step stmt with
    | Sqlite3.Rc.ROW ->
        let page = match Sqlite3.column stmt 0 with Sqlite3.Data.INT n -> Int64.to_int n | _ -> 1 in
        let label = match Sqlite3.column stmt 1 with Sqlite3.Data.TEXT s -> s | _ -> "" in
        let created = match Sqlite3.column stmt 2 with Sqlite3.Data.TEXT s -> s | _ -> "" in
        results := (page, label, created) :: !results;
        loop ()
    | _ -> ()
  in
  loop ();
  _finalize stmt;
  List.rev !results

(** 读取一本书的全部书签（含锚点），用于书签列表与当前页判断 *)
let get_bookmarks_for_book (db : t) (book_id : string) : bookmark list =
  let sql = Printf.sprintf
      "SELECT %s FROM bookmarks WHERE book_id = ? ORDER BY page, created_at, id"
      bookmark_select_columns in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.TEXT book_id);
  let results = ref [] in
  let rec loop () =
    match Sqlite3.step stmt with
    | Sqlite3.Rc.ROW -> results := read_bookmark_row stmt :: !results; loop ()
    | _ -> ()
  in
  loop ();
  _finalize stmt;
  List.rev !results

(** 旧书签回填稳定锚点（固定版式用页索引，流式书籍用章节字符偏移） *)
let update_bookmark_anchor (db : t) (bookmark_id : int)
                           (chapter_index : int) (char_offset : int) : unit =
  let sql = "UPDATE bookmarks SET chapter_index = ?, char_offset = ? WHERE id = ?" in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.INT (Int64.of_int chapter_index));
  _bind stmt 2 (Sqlite3.Data.INT (Int64.of_int char_offset));
  _bind stmt 3 (Sqlite3.Data.INT (Int64.of_int bookmark_id));
  _step stmt;
  _finalize stmt

let delete_bookmark (db : t) (bookmark_id : int) : unit =
  let sql = "DELETE FROM bookmarks WHERE id = ?" in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.INT (Int64.of_int bookmark_id));
  _step stmt;
  _finalize stmt

(** ── 设置操作 ── *)

let save_setting (db : t) (key : string) (value : string) : unit =
  let sql = {sql|
    INSERT INTO settings (key, value) VALUES (?, ?)
    ON CONFLICT(key) DO UPDATE SET value=excluded.value
  |sql} in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.TEXT key);
  _bind stmt 2 (Sqlite3.Data.TEXT value);
  _step stmt;
  _finalize stmt

let load_setting (db : t) (key : string) : string option =
  let sql = "SELECT value FROM settings WHERE key = ?" in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.TEXT key);
  let result = ref None in
  (match Sqlite3.step stmt with
   | Sqlite3.Rc.ROW ->
       (match Sqlite3.column stmt 0 with
        | Sqlite3.Data.TEXT s -> result := Some s
        | _ -> ())
   | _ -> ());
  _finalize stmt;
  !result

(** ── 翻译历史操作 ── *)

type translation_history = {
  th_id : int;
  th_book_id : string;
  th_source_text : string;
  th_translated_text : string;
  th_detected_lang : string;
  th_target_lang : string;
  th_provider : string;
  th_created_at : string;
}

(** 记录一条成功的翻译；仅保留最近 200 条 *)
let add_translation_history (db : t) ?(book_id = "") ~(source_text : string)
    ~(translated_text : string) ~(detected_lang : string)
    ~(target_lang : string) ~(provider : string) () : int =
  let sql = {sql|
    INSERT INTO translation_history
      (book_id, source_text, translated_text, detected_lang, target_lang,
       provider, created_at)
    VALUES (?, ?, ?, ?, ?, ?, datetime('now','localtime'))
  |sql} in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.TEXT book_id);
  _bind stmt 2 (Sqlite3.Data.TEXT source_text);
  _bind stmt 3 (Sqlite3.Data.TEXT translated_text);
  _bind stmt 4 (Sqlite3.Data.TEXT detected_lang);
  _bind stmt 5 (Sqlite3.Data.TEXT target_lang);
  _bind stmt 6 (Sqlite3.Data.TEXT provider);
  _step stmt;
  _finalize stmt;
  let new_id = Int64.to_int (Sqlite3.last_insert_rowid db) in
  ignore (_exec db
            "DELETE FROM translation_history WHERE id NOT IN              (SELECT id FROM translation_history ORDER BY id DESC LIMIT 200)");
  new_id

let get_translation_history (db : t) ?(limit = 100) () : translation_history list =
  let limit = max 1 (min 500 limit) in
  let sql =
    "SELECT id, source_text, translated_text, detected_lang, target_lang,      provider, book_id, created_at FROM translation_history      ORDER BY id DESC LIMIT ?"
  in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.INT (Int64.of_int limit));
  let results = ref [] in
  let rec loop () =
    match Sqlite3.step stmt with
    | Sqlite3.Rc.ROW ->
        let get_int idx =
          match Sqlite3.column stmt idx with
          | Sqlite3.Data.INT n -> Int64.to_int n
          | _ -> 0
        in
        let get_text idx =
          match Sqlite3.column stmt idx with
          | Sqlite3.Data.TEXT s -> s
          | _ -> ""
        in
        results := {
          th_id = get_int 0;
          th_source_text = get_text 1;
          th_translated_text = get_text 2;
          th_detected_lang = get_text 3;
          th_target_lang = get_text 4;
          th_provider = get_text 5;
          th_book_id = get_text 6;
          th_created_at = get_text 7;
        } :: !results;
        loop ()
    | _ -> ()
  in
  loop ();
  _finalize stmt;
  List.rev !results

let delete_translation_history (db : t) (history_id : int) : unit =
  let sql = "DELETE FROM translation_history WHERE id = ?" in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.INT (Int64.of_int history_id));
  _step stmt;
  _finalize stmt

let clear_translation_history (db : t) : unit =
  ignore (_exec db "DELETE FROM translation_history")

(** ── 固定版式图形标注（手写/箭头/矩形/图章）── *)

type annotation = {
  an_id : int;
  an_book_id : string;
  an_page_index : int;   (* 0-based 页索引 *)
  an_kind : string;      (* "ink" | "arrow" | "rect" | "stamp" *)
  an_color : string;
  an_width : float;      (* 线宽，页面短边归一化比例 *)
  an_data : string;      (* JSON 几何数据 *)
  an_created_at : string;
}

let add_annotation (db : t) (book_id : string) (page_index : int)
    (kind : string) (color : string) (width : float) (data : string) : int =
  let sql = {sql|
    INSERT INTO annotations (book_id, page_index, kind, color, width, data)
    VALUES (?, ?, ?, ?, ?, ?)
  |sql} in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.TEXT book_id);
  _bind stmt 2 (Sqlite3.Data.INT (Int64.of_int page_index));
  _bind stmt 3 (Sqlite3.Data.TEXT kind);
  _bind stmt 4 (Sqlite3.Data.TEXT color);
  _bind stmt 5 (Sqlite3.Data.FLOAT width);
  _bind stmt 6 (Sqlite3.Data.TEXT data);
  _step stmt;
  _finalize stmt;
  Int64.to_int (Sqlite3.last_insert_rowid db)

let get_annotations_for_book (db : t) (book_id : string) : annotation list =
  let sql =
    "SELECT id, book_id, page_index, kind, color, width, data, created_at \
     FROM annotations WHERE book_id = ? ORDER BY page_index, id"
  in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.TEXT book_id);
  let results = ref [] in
  let rec loop () =
    match Sqlite3.step stmt with
    | Sqlite3.Rc.ROW ->
        let get_int idx =
          match Sqlite3.column stmt idx with
          | Sqlite3.Data.INT n -> Int64.to_int n
          | _ -> 0
        in
        let get_text idx =
          match Sqlite3.column stmt idx with
          | Sqlite3.Data.TEXT s -> s
          | _ -> ""
        in
        let get_float idx =
          match Sqlite3.column stmt idx with
          | Sqlite3.Data.FLOAT f -> f
          | Sqlite3.Data.INT n -> Int64.to_float n
          | _ -> 0.0
        in
        results := {
          an_id = get_int 0;
          an_book_id = get_text 1;
          an_page_index = get_int 2;
          an_kind = get_text 3;
          an_color = get_text 4;
          an_width = get_float 5;
          an_data = get_text 6;
          an_created_at = get_text 7;
        } :: !results;
        loop ()
    | _ -> ()
  in
  loop ();
  _finalize stmt;
  List.rev !results

let update_annotation_data (db : t) (annotation_id : int) (data : string) : unit =
  let sql = "UPDATE annotations SET data = ? WHERE id = ?" in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.TEXT data);
  _bind stmt 2 (Sqlite3.Data.INT (Int64.of_int annotation_id));
  _step stmt;
  _finalize stmt

let update_annotation_color (db : t) (annotation_id : int) (color : string) : unit =
  let sql = "UPDATE annotations SET color = ? WHERE id = ?" in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.TEXT color);
  _bind stmt 2 (Sqlite3.Data.INT (Int64.of_int annotation_id));
  _step stmt;
  _finalize stmt

let delete_annotation (db : t) (annotation_id : int) : unit =
  let sql = "DELETE FROM annotations WHERE id = ?" in
  let stmt = Sqlite3.prepare db sql in
  _bind stmt 1 (Sqlite3.Data.INT (Int64.of_int annotation_id));
  _step stmt;
  _finalize stmt

(** ── 书籍 ID 迁移 ── *)

let _exec_bound (db : t) (sql : string) (bind : Sqlite3.stmt -> unit) : unit =
  let stmt = Sqlite3.prepare db sql in
  bind stmt;
  _step stmt;
  _finalize stmt

let _query_int (db : t) (sql : string) (bind : Sqlite3.stmt -> unit) : int option =
  let stmt = Sqlite3.prepare db sql in
  bind stmt;
  let result =
    match Sqlite3.step stmt with
    | Sqlite3.Rc.ROW ->
        (match Sqlite3.column stmt 0 with
         | Sqlite3.Data.INT n -> Some (Int64.to_int n)
         | _ -> Some 0)
    | _ -> None
  in
  _finalize stmt;
  result

let _book_exists (db : t) (book_id : string) : bool =
  _query_int db "SELECT 1 FROM books WHERE id = ?"
    (fun stmt -> _bind stmt 1 (Sqlite3.Data.TEXT book_id)) <> None

let _delete_setting (db : t) (key : string) : unit =
  _exec_bound db "DELETE FROM settings WHERE key = ?"
    (fun stmt -> _bind stmt 1 (Sqlite3.Data.TEXT key))

(** 把旧书籍 ID（旧版按文件路径 MD5）下的书籍、高亮、笔记、书签、
    阅读进度与锚点迁移到新 ID（文件内容 MD5）。新 ID 已有记录时合并：
    笔记/高亮/书签全部并入，阅读进度与锚点保留新 ID 已保存的值。 *)
let migrate_book_id (db : t) (old_id : string) (new_id : string) : unit =
  if old_id <> "" && new_id <> "" && old_id <> new_id then begin
    ignore (_exec db "BEGIN IMMEDIATE;");
    (try
       let old_exists = _book_exists db old_id in
       let new_exists = _book_exists db new_id in
       if old_exists && not new_exists then begin
         _exec_bound db
           {sql|
             INSERT INTO books (id, title, author, file_path, total_pages, last_page, added_at)
             SELECT ?, title, author, file_path, total_pages, last_page, added_at
             FROM books WHERE id = ?
           |sql}
           (fun stmt ->
              _bind stmt 1 (Sqlite3.Data.TEXT new_id);
              _bind stmt 2 (Sqlite3.Data.TEXT old_id))
       end else if old_exists && new_exists then begin
         let old_page =
           match _query_int db "SELECT last_page FROM books WHERE id = ?"
                   (fun stmt -> _bind stmt 1 (Sqlite3.Data.TEXT old_id)) with
           | Some p -> p | None -> 1
         in
         let new_page =
           match _query_int db "SELECT last_page FROM books WHERE id = ?"
                   (fun stmt -> _bind stmt 1 (Sqlite3.Data.TEXT new_id)) with
           | Some p -> p | None -> 1
         in
         if old_page > new_page && old_page > 1 then
           _exec_bound db "UPDATE books SET last_page = ? WHERE id = ?" (fun stmt ->
             _bind stmt 1 (Sqlite3.Data.INT (Int64.of_int old_page));
             _bind stmt 2 (Sqlite3.Data.TEXT new_id))
       end;
       List.iter (fun table ->
         _exec_bound db
           (Printf.sprintf "UPDATE %s SET book_id = ? WHERE book_id = ?" table)
           (fun stmt ->
              _bind stmt 1 (Sqlite3.Data.TEXT new_id);
              _bind stmt 2 (Sqlite3.Data.TEXT old_id))
       ) ["highlights"; "notes"; "bookmarks"];
       if old_exists then
         _exec_bound db "DELETE FROM books WHERE id = ?"
           (fun stmt -> _bind stmt 1 (Sqlite3.Data.TEXT old_id));
       List.iter (fun prefix ->
         let old_key = prefix ^ old_id in
         let new_key = prefix ^ new_id in
         (match load_setting db old_key with
          | Some v when load_setting db new_key = None ->
              save_setting db new_key v
          | _ -> ());
         _delete_setting db old_key
       ) ["anchor_"; "page_"];
       ignore (_exec db "COMMIT;")
     with e ->
       ignore (_exec db "ROLLBACK;");
       raise e)
  end

(** 关闭数据库 *)
let close (db : t) : unit =
  ignore (Sqlite3.db_close db)
