(* The packages a project pins with pin-depends, resolved on the host into opam
   files the build's repository can carry like any other.

   A git source is fetched one commit deep, as Source_stage fetches one, and
   its opam file read from that commit.  An archive is downloaded into the
   host's download cache and unpacked, as opam unpacks a pinned archive.  The
   opam file is given the pinned name and version, as opam pin gives it, and a
   url that fixes the source: a git URL naming the commit rather than whatever
   branch or tag the pin-depends gave, an archive's URL with the checksum of
   what was downloaded.  The url is part of the layer hash, so a layer built
   from one commit or archive is never taken for another.  From there the
   package is staged and installed offline like any other, on every platform,
   since nothing here runs anywhere but the host.

   Pins are followed into the opam files they fetch, so a pinned package's own
   pin-depends are honoured as opam honours them.  A project's own package is
   never replaced by a pin of the same name, and two pins of one name that
   disagree are refused rather than one of them picked.

   git and http(s) archives are resolved: hg and darcs sources and local paths
   are not. *)

(* Where opam looks for a package's opam file in a pinned source, in the order
   it looks (OpamPinned.files_in_source). *)
let opam_paths name = [ name ^ ".opam"; "opam"; "opam/" ^ name ^ ".opam"; "opam/opam" ]

let not_found name where = Error (Printf.sprintf "no opam file in %s (looked for %s)" where (String.concat ", " (opam_paths name)))

(* [opam] given the pinned name and version, and [url] as its source. *)
let pinned pkg ~filename text url =
  OpamFile.OPAM.read_from_string ~filename text
  |> OpamFile.OPAM.with_name (OpamPackage.name pkg)
  |> OpamFile.OPAM.with_version (OpamPackage.version pkg)
  |> OpamFile.OPAM.with_url url

let fetch_git pkg url =
  let name = OpamPackage.Name.to_string (OpamPackage.name pkg) in
  let work = Filename.temp_dir "day10-pin-" "" in
  Fun.protect ~finally:(fun () -> OpamFilename.rmdir (OpamFilename.Dir.of_string work)) @@ fun () ->
  let git = Source_stage.git ~work in
  let _ = git [ "init"; "--bare"; "--quiet" ] in
  let commit = Source_stage.fetch_commit ~work ~remote:(OpamUrl.base_url url) ~refspec:(Option.value ~default:"HEAD" url.OpamUrl.hash) in
  (* Blobs only, so a directory called opam is not taken for a file. *)
  let files = Source_stage.split0 (git [ "ls-tree"; "-r"; "-z"; "--name-only"; commit ]) in
  match List.find_opt (fun path -> List.mem path files) (opam_paths name) with
  | None -> not_found name commit
  | Some path ->
      let filename = OpamFile.make (OpamFilename.raw (OpamUrl.to_string url ^ ":" ^ path)) in
      let url = OpamFile.URL.create { url with OpamUrl.hash = Some commit } in
      (* git show writes the blob as it is stored, so a Windows host's autocrlf
         does not get the chance to rewrite it. *)
      Ok (pinned pkg ~filename (git [ "show"; commit ^ ":" ^ path ]) url, url)

(* The archive goes into [downloads] under its sha256, where staging the
   package finds it rather than downloading it again. *)
let fetch_archive ~downloads pkg url =
  let name = OpamPackage.Name.to_string (OpamPackage.name pkg) in
  let work = Filename.temp_dir "day10-pin-" "" in
  Fun.protect ~finally:(fun () -> OpamFilename.rmdir (OpamFilename.Dir.of_string work)) @@ fun () ->
  let failures = ref [] in
  let note m = failures := m :: !failures in
  Os.mkdir ~parents:true downloads;
  match Source_stage.fetch ~note ~dir:downloads (OpamFile.URL.create url) [] with
  | None -> Error (String.concat "; " (List.rev !failures))
  | Some tmp -> (
      let hashes = Source_stage.keep ~cache:downloads tmp [] in
      let src = Path.(work / "src") in
      (* Unpacked as opam unpacks a pinned archive, its one top-level directory
         taken as the root. *)
      OpamFilename.extract (OpamFilename.of_string (Source_stage.path downloads (List.hd hashes))) (OpamFilename.Dir.of_string src);
      let is_file path = Sys.file_exists path && not (Sys.is_directory path) in
      match List.find_opt (fun path -> is_file Path.(src / path)) (opam_paths name) with
      | None -> not_found name (OpamUrl.to_string url)
      | Some path ->
          let filename = OpamFile.make (OpamFilename.raw (OpamUrl.to_string url ^ ":" ^ path)) in
          let url = OpamFile.URL.create ~checksum:hashes url in
          Ok (pinned pkg ~filename (Os.read_from_file Path.(src / path)) url, url))

(* [pkg]'s opam file from [url], ready to go in a repository, and its source as
   resolved: a git URL at a commit, or an archive's URL and checksum. *)
let archive_extensions = [ ".tar.gz"; ".tgz"; ".tar.bz2"; ".tbz"; ".tar.xz"; ".txz"; ".tar"; ".zip" ]

let fetch ~downloads pkg url =
  let archive_file = List.exists (Filename.check_suffix url.OpamUrl.path) archive_extensions in
  try
    match url.OpamUrl.backend with
    | `git -> fetch_git pkg url
    | `http -> fetch_archive ~downloads pkg url
    (* opam takes a file:// URL for rsync, an archive's included. *)
    | `rsync when url.OpamUrl.transport = "file" && archive_file -> fetch_archive ~downloads pkg url
    | `rsync -> Error "day10 resolves only git and archive pin-depends, not local paths"
    | `hg | `darcs -> Error "day10 resolves only git and archive pin-depends"
  with
  | Failure m | Sys_error m -> Error m
  | e -> Error (Printexc.to_string e)

let same_source a b =
  OpamUrl.equal (OpamFile.URL.url a) (OpamFile.URL.url b)
  && List.equal (fun x y -> OpamHash.compare x y = 0) (OpamFile.URL.checksum a) (OpamFile.URL.checksum b)

let describe u =
  let url = OpamUrl.to_string (OpamFile.URL.url u) in
  match OpamFile.URL.checksum u with [] -> url | h :: _ -> Printf.sprintf "%s (%s)" url (OpamHash.to_string h)

(* Every package pinned by the pin-depends of the packages named in [follow],
   and of the packages those pins fetch in turn.  [local] is every package of
   the project, as find_local_packages reads them, none of which a pin
   replaces.  Archives are downloaded into [downloads].  Error says which pin
   could not be resolved and who asked for it. *)
let resolve ~downloads ~(local : (string * OpamFile.OPAM.t) list) ~follow =
  let is_local name = List.mem_assoc (OpamPackage.Name.to_string name) local in
  (* The pin-depends of [opam], each with who asked for it. *)
  let pins ~by opam = List.map (fun (pkg, url) -> (pkg, url, by)) (OpamFile.OPAM.pin_depends opam) in
  (* [seen] maps each name resolved so far to its package, the URL first given
     for it, its source as resolved, and who asked for it.  [todo] is
     worked through in order, a fetched package's own pins going on the end. *)
  let rec go seen resolved todo =
    match todo with
    | [] -> Ok (List.rev resolved)
    | (pkg, url, by) :: todo -> (
        let name = OpamPackage.name pkg in
        let prior = OpamPackage.Name.Map.find_opt name seen in
        if is_local name then begin
          OpamConsole.warning "pin-depends: %s in %s is a package of this project, which is used instead" (OpamPackage.to_string pkg) by;
          go seen resolved todo
        end
        else
          match prior with
          | Some (pkg', url', _, _) when OpamPackage.equal pkg pkg' && OpamUrl.equal url url' -> go seen resolved todo
          | _ -> (
              match fetch ~downloads pkg url with
              | Error m -> Error (Printf.sprintf "pin-depends: cannot resolve %s from %s, asked for by %s: %s" (OpamPackage.to_string pkg) (OpamUrl.to_string url) by m)
              | Ok (opam, source) -> (
                  match prior with
                  | Some (pkg', _, source', _) when OpamPackage.equal pkg pkg' && same_source source source' -> go seen resolved todo
                  | Some (pkg', _, source', by') ->
                      Error
                        (Printf.sprintf "pin-depends disagree: %s pins %s to %s, and %s pins %s to %s" by' (OpamPackage.to_string pkg') (describe source') by
                           (OpamPackage.to_string pkg) (describe source))
                  | None ->
                      OpamConsole.note "pin-depends: %s -> %s" (OpamPackage.to_string pkg) (describe source);
                      let seen = OpamPackage.Name.Map.add name (pkg, url, source, by) seen in
                      (* The repository's copy drops pin-depends: they are followed here. *)
                      let resolved = (pkg, OpamFile.OPAM.with_pin_depends [] opam) :: resolved in
                      go seen resolved (todo @ pins ~by:(OpamPackage.to_string pkg) opam))))
  in
  let followed = List.filter (fun (name, _) -> List.mem name follow) local in
  go OpamPackage.Name.Map.empty [] (List.concat_map (fun (name, opam) -> pins ~by:(name ^ ".opam") opam) followed)
