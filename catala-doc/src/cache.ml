(* This file is part of catala-doc, a multi-target documentation generator for
   Catala projects. Copyright (C) 2026 Inria, contributors: Gautier Raimondi
   <gautier.raimondi@cnaf.fr>

   Licensed under the Apache License, Version 2.0 (the "License"); you may not
   use this file except in compliance with the License. You may obtain a copy of
   the License at

   http://www.apache.org/licenses/LICENSE-2.0

   Unless required by applicable law or agreed to in writing, software
   distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
   WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
   License for the specific language governing permissions and limitations under
   the License. *)

open Catala_utils

let rec ensure_dir_safe dir =
  if dir = "" || dir = "." || File.dirname dir = dir then ()
  else
    match Sys.is_directory dir with
    | true -> ()
    | false ->
      Message.error "Directory %a exists but is not a directory" File.format dir
    | exception Sys_error _ -> (
      ensure_dir_safe (File.dirname dir);
      try Unix.mkdir dir 0o755
      with Unix.Unix_error (Unix.EEXIST, _, _) ->
        if not (try Sys.is_directory dir with Sys_error _ -> false) then
          Message.error "Directory %a exists but is not a directory" File.format
            dir)

let runtime_stamp_lazy =
  lazy
    (let exe_sig =
       try
         let exe = Unix.realpath Sys.executable_name in
         let st = Unix.stat exe in
         Printf.sprintf "%d:%d:%.6f" st.Unix.st_ino st.Unix.st_size
           st.Unix.st_mtime
       with Unix.Unix_error _ | Sys_error _ -> "unknown"
     in
     Printf.sprintf "ocaml=%s|exe=%s" Sys.ocaml_version exe_sig)

let runtime_stamp () = Lazy.force runtime_stamp_lazy

let atomic_write ~bin path write_fn =
  let dir = File.dirname path in
  ensure_dir_safe dir;
  (* We cannot use File.temp_file here because of the forced temp_dir. *)
  let tmp = Filename.temp_file ~temp_dir:dir ".catala_doc_tmp_" "" in
  try
    File.with_out_channel ~bin tmp write_fn;
    if Sys.win32 && Sys.file_exists path then Sys.remove path;
    Unix.rename tmp path
  with exn ->
    (try Sys.remove tmp with Sys_error _ -> ());
    raise exn

let write_bytes_if_changed ~bin (path : string) (data : bytes) : unit =
  ensure_dir_safe (File.dirname path);
  let unchanged =
    if Sys.file_exists path then
      try
        File.with_in_channel ~bin path (fun ic ->
            String.equal (In_channel.input_all ic) (Bytes.unsafe_to_string data))
      with Sys_error _ -> false
    else false
  in
  if not unchanged then atomic_write ~bin path (fun oc -> output_bytes oc data)

let write_string_if_changed (path : string) (content : string) : unit =
  write_bytes_if_changed ~bin:false path (Bytes.unsafe_of_string content)

module Make (S : sig
  type t

  val tag : string
end) =
struct
  let magic () =
    Printf.sprintf "CATALA_DOC_CACHE|%s|%s\n" S.tag (runtime_stamp ())

  let encode (v : S.t) : bytes =
    let hdr = magic () in
    let payload = Marshal.to_bytes v [] in
    let mlen = String.length hdr in
    let plen = Bytes.length payload in
    let out = Bytes.create (mlen + plen) in
    Bytes.blit_string hdr 0 out 0 mlen;
    Bytes.blit payload 0 out mlen plen;
    out

  let write (path : string) (v : S.t) : unit =
    let data = encode v in
    atomic_write ~bin:true path (fun oc -> output_bytes oc data)

  let write_if_changed (path : string) (v : S.t) : unit =
    write_bytes_if_changed ~bin:true path (encode v)

  let read (path : string) : S.t =
    let expected = magic () in
    let ic =
      try open_in_bin path
      with Sys_error msg ->
        Message.error "Cannot read catala-doc cache file %s: %s" path msg
    in
    Fun.protect
      ~finally:(fun () -> close_in_noerr ic)
      (fun () ->
        let mlen = String.length expected in
        let hdr =
          try really_input_string ic mlen
          with End_of_file ->
            Message.error
              "Truncated or invalid catala-doc cache file (%s): %s (try \
               removing _build/catala-doc)"
              S.tag path
        in
        if hdr <> expected then
          Message.error
            "Outdated or incompatible catala-doc cache file (%s): %s (try \
             removing _build/catala-doc)"
            S.tag path;
        try (Marshal.from_channel ic : S.t)
        with End_of_file | Failure _ ->
          Message.error
            "Corrupted catala-doc cache file (%s): %s (try removing \
             _build/catala-doc)"
            S.tag path)
end
