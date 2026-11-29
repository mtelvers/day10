(* The container the image is exported from, let go of when the export ends:
   see Cleanup. *)
let container name () = Os.quiet "sudo" [ "docker"; "rm"; "-f"; name ]

let build ~(config : Config.t) ~(dist : Dist.t) ~temp_dir ~depexts _opam_repository build_log uid gid =
  let base_image = Dist.base_image ~arch:config.arch ~distribution:config.os_distribution ~version:config.os_version in
  let dockerfile = Dockerfile_gen.dockerfile ~dist ~arch:config.arch ~base_image ~uid ~gid in
  let dockerfile_path = Path.(temp_dir / "Dockerfile") in
  let () = Os.write_to_file dockerfile_path (Dockerfile.string_of_t dockerfile) in
  (* In the build context, for the Dockerfile's prefetch to COPY. *)
  let () = Util.write_depexts Path.(temp_dir / "depexts") depexts in
  let tag = Printf.sprintf "day10-%s:%s" config.os_distribution config.os_version in
  (* --pull because the default is to prefer whatever the builder has already
     cached for the tag, so a base image can otherwise be rebuilt from a
     resolution made months ago.  --no-cache because --pull refreshes only the
     FROM image: while its digest and the depexts are unchanged, the apt
     update layer is a cache hit and the rebuilt base keeps an index from
     whenever that layer was first built, which 404s once the mirror moves on. *)
  let build_result =
    Os.exec ~stdout:build_log ~stderr:build_log ~tee:config.log [ "docker"; "build"; "--pull"; "--no-cache"; "-t"; tag; temp_dir ]
  in
  match build_result with
  | 0 ->
      let rootfs = Path.(temp_dir / "fs") in
      let name = Filename.basename temp_dir in
      let () = Os.mkdir rootfs in
      Cleanup.with_resource (container name) @@ fun () ->
      let _ = Os.sudo [ "docker"; "create"; "--name"; name; tag ] in
      let () = Os.run (String.concat " " [ "sudo"; "docker"; "export"; name; "|"; "sudo"; "tar"; "-xf"; "-"; "-C"; rootfs ]) |> print_string in
      let _ = Os.sudo [ "docker"; "rm"; name ] in
      let _ = Os.sudo [ "sh"; "-c"; ("rm -f " ^ Path.(rootfs / "home" / "opam" / ".opam" / "repo" / "state-*.cache")) ] in
      let _ = Os.sudo [ "rm"; "-f"; Path.(rootfs / "home" / "opam" / ".opam" / "default" / ".opam-switch" / "packages" / "cache") ] in
      0
  | build_result -> build_result
