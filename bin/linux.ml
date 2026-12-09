type t = {
  config : Config.t;
  uid : int;
  gid : int;
}

let hostname = "builder"

let env ~(config : Config.t) =
  [
    ("PATH", "/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin");
    ("HOME", "/home/opam");
    ("CI", "true");
    ("OPAM_REPO_CI", "true");
    ("OPAMYES", "1");
    ("OPAMERRLOGLEN", "0");
    ("OPAMPRECISETRACKING", "1");
    ("OPAMJOBS", string_of_int (Option.value ~default:Os.default_jobs config.opam_jobs));
  ]

(* This is a subset of the capabilities that Docker uses by default.
     These control what root can do in the container.
     If the init process is non-root, permitted, effective and ambient sets are cleared.
     See capabilities(7) for full details. *)
let default_linux_caps =
  [
    (* Make arbitrary changes to file UIDs and GIDs *)
    "CAP_CHOWN";
    (* Bypass file read, write, and execute permission checks. *)
    "CAP_DAC_OVERRIDE";
    (* Set SUID/SGID bits. *)
    "CAP_FSETID";
    (* Bypass permission checks. *)
    "CAP_FOWNER";
    (* Create special files using mknod. *)
    "CAP_MKNOD";
    (* Make arbitrary manipulations of process GIDs. *)
    "CAP_SETGID";
    (* Make arbitrary manipulations of process UIDs. *)
    "CAP_SETUID";
    (* Set arbitrary capabilities on a file. *)
    "CAP_SETFCAP";
    (* Add any capability from bounding set to inheritable set. *)
    "CAP_SETPCAP";
    (* Use chroot. *)
    "CAP_SYS_CHROOT";
    (* Bypass permission checks for sending signals. *)
    "CAP_KILL";
    (* Write records to kernel auditing log. *)
    "CAP_AUDIT_WRITE";
  ]

(* What a container gets for stdin.  Never a terminal: with terminal false in
   the config runc passes its own descriptors straight through, so the container
   would hold day10's, and sudo -- use_pty here -- runs it on a pty of its own
   in a process group that is not always that pty's foreground.  Reading a
   terminal from a background process group raises SIGTTIN, which runc's init
   cannot catch, and it stops there before the container ever starts.

   A pipe or a file is inherited as it is: that is how data is fed to a command
   given to exec, and it carries no such hazard.  None rather than a path, so it
   is the descriptor itself and not a fresh open of it -- reopening a regular
   file would start reading from the beginning. *)
let container_stdin () = if Unix.isatty Unix.stdin then Some Os.null else None

let strings xs = `List (List.map (fun x -> `String x) xs)

let make ~root ~cwd ~argv ~hostname ~uid ~gid ~env ~mounts ~network : Yojson.Safe.t =
  `Assoc
    [
      ("ociVersion", `String "1.0.1-dev");
      ( "process",
        `Assoc
          [
            ("terminal", `Bool false);
            ("user", `Assoc [ ("uid", `Int uid); ("gid", `Int gid) ]);
            ("args", strings argv);
            ("env", strings (List.map (fun (k, v) -> Printf.sprintf "%s=%s" k v) env));
            ("cwd", `String cwd);
            ( "capabilities",
              `Assoc
                [
                  (* Limits capabilities gained on execve. *)
                  ("bounding", strings default_linux_caps);
                  (* Checked by kernel to decide access *)
                  ("effective", strings default_linux_caps);
                  (* Preserved across an execve (if root, or cap in ambient set) *)
                  ("inheritable", strings default_linux_caps);
                  (* Limiting superset for the effective capabilities *)
                  ("permitted", strings default_linux_caps);
                ] );
            ("rlimits", `List [ `Assoc [ ("type", `String "RLIMIT_NOFILE"); ("hard", `Int 1024); ("soft", `Int 1024) ] ]);
            ("noNewPrivileges", `Bool false);
          ] );
      ("root", `Assoc [ ("path", `String root); ("readonly", `Bool false) ]);
      ("hostname", `String hostname);
      ( "mounts",
        `List
          (Mount.user_mounts mounts
          @ [
              Mount.make "/proc" ~options:[ (* TODO: copy to others? *) "nosuid"; "noexec"; "nodev" ] ~ty:"proc" ~src:"proc";
              (* Not noexec, unlike the mounts around it: a build or test suite
                 may stage a binary in /tmp and run it. *)
              Mount.make "/tmp" ~ty:"tmpfs" ~src:"tmpfs" ~options:[ "nosuid"; "noatime"; "nodev"; "mode=1777" ];
              Mount.make "/dev" ~ty:"tmpfs" ~src:"tmpfs" ~options:[ "nosuid"; "strictatime"; "mode=755"; "size=65536k" ];
              Mount.make "/dev/pts" ~ty:"devpts" ~src:"devpts" ~options:[ "nosuid"; "noexec"; "newinstance"; "ptmxmode=0666"; "mode=0620"; "gid=5" (* tty *) ];
              Mount.make "/sys" (* This is how Docker does it. runc's default is a bit different. *) ~ty:"sysfs" ~src:"sysfs"
                ~options:[ "nosuid"; "noexec"; "nodev"; "ro" ];
              Mount.make "/sys/fs/cgroup" ~ty:"cgroup" ~src:"cgroup" ~options:[ "ro"; "nosuid"; "noexec"; "nodev" ];
              Mount.make "/dev/shm" ~ty:"tmpfs" ~src:"shm" ~options:[ "nosuid"; "noexec"; "nodev"; "mode=1777"; "size=65536k" ];
              Mount.make "/dev/mqueue" ~ty:"mqueue" ~src:"mqueue" ~options:[ "nosuid"; "noexec"; "nodev" ];
            ]
          @ if network then [ Mount.make "/etc/resolv.conf" ~ty:"bind" ~src:"/etc/resolv.conf" ~options:[ "ro"; "rbind"; "rprivate" ] ] else []) );
      ( "linux",
        `Assoc
          [
            ( "namespaces",
              `List
                (List.map
                   (fun namespace -> `Assoc [ ("type", `String namespace) ])
                   ((if network then [] else [ "network" ]) @ [ "pid"; "ipc"; "uts"; "mount" ])) );
            ( "maskedPaths",
              strings
                [
                  "/proc/acpi";
                  "/proc/asound";
                  "/proc/kcore";
                  "/proc/keys";
                  "/proc/latency_stats";
                  "/proc/timer_list";
                  "/proc/timer_stats";
                  "/proc/sched_debug";
                  "/sys/firmware";
                  "/proc/scsi";
                ] );
            ("readonlyPaths", strings [ "/proc/bus"; "/proc/fs"; "/proc/irq"; "/proc/sys"; "/proc/sysrq-trigger" ]);
            ( "seccomp",
              `Assoc
                ([
                   ("defaultAction", `String "SCMP_ACT_ALLOW");
                   ( "syscalls",
                     `List
                       [
                         `Assoc
                           [
                             (* Sync calls are pointless for the builder, because if the computer crashes then we'll
                               just throw the build dir away and start again. And btrfs sync is really slow.
                               Based on https://bblank.thinkmo.de/using-seccomp-to-filter-sync-operations.html
                               Note: requires runc >= v1.0.0-rc92. *)
                             ("names", strings [ "fsync"; "fdatasync"; "msync"; "sync"; "syncfs"; "sync_file_range" ]);
                             ("action", `String "SCMP_ACT_ERRNO");
                             ("errnoRet", `Int 0);
                             (* Return error "success" *)
                           ];
                       ] );
                 ]
                @ [ ("architectures", strings [ "SCMP_ARCH_X86_64"; "SCMP_ARCH_X86"; "SCMP_ARCH_X32" ]) ]) );
          ] );
    ]

let init ~(config : Config.t) =
  (* If the effective UID is 0 but the actual UID is <> 0 then we have a SUID binary *)
  (* Set the actual UID to 0, as SUID is not inherited *)
  if Unix.geteuid () = 0 && Unix.getuid () <> 0 then Unix.setuid 0;
  if Unix.getegid () = 0 && Unix.getgid () <> 0 then Unix.setgid 0;
  { config; uid = 1000; gid = 1000 }

let deinit ~t:_ = ()
let config ~t = t.config

let arch = Os.arch
let fork = Os.fork

(* A layer is root-owned, since the container ran as root to install depexts,
   so only root can delete it. *)
let remove = Os.sudo_rm
let temp_dir path () = if Sys.file_exists path then Os.quiet "sudo" [ "rm"; "-rf"; path ]

(* The overlay a build mounts at [temp/rootfs], and any merge mount under it, are
   still mounted if the build was killed, so [rm] would hit "Device or resource
   busy". Unmount every mountpoint at or under [path], deepest first (a parent
   will not unmount while a child is still on it), then delete the tree. The list
   comes from /proc/self/mountinfo, whose fifth field is the mountpoint. *)
let mounts_under path =
  match Os.read_from_file "/proc/self/mountinfo" with
  | exception _ -> []
  | contents ->
    String.split_on_char '\n' contents
    |> List.filter_map (fun line ->
           match String.split_on_char ' ' line with
           | _ :: _ :: _ :: _ :: mp :: _ -> Some mp
           | _ -> None)
    |> List.filter (fun mp ->
           String.equal mp path
           || (String.length mp > String.length path
               && String.equal (String.sub mp 0 (String.length path + 1)) (path ^ "/")))
    |> List.sort (fun a b -> compare (String.length b) (String.length a))

let reclaim_temp path =
  List.iter (fun mp -> Os.quiet "sudo" [ "umount"; mp ]) (mounts_under path);
  temp_dir path ()

(* What a build holds, and how each is let go of when it ends: see Cleanup. *)
let mount path () = if Os.sudo ~stdout:Os.null ~stderr:Os.null [ "mountpoint"; "-q"; path ] = 0 then Os.quiet "sudo" [ "umount"; path ]
let runc_container name () = Os.quiet "sudo" [ "runc"; "delete"; "-f"; name ]

let run ~t ~temp_dir ~depexts opam_repository build_log =
  let config = t.config in
  match Dist.of_config ~os_family:config.os_family ~distribution:config.os_distribution ~version:config.os_version with
  | Some dist -> Docker.build ~config ~dist ~temp_dir ~depexts opam_repository build_log t.uid t.gid
  | None ->
      failwith
        (Printf.sprintf "Unsupported OS family '%s' for Linux container. Currently supported: debian, fedora, alpine, suse, arch" config.os_family)

(* A package is built with no network: its sources are fetched on the host
   and staged in the build's copy of the repository (Source_stage).  A package
   with depexts first has them installed in a container of their own with the
   network, by opam and the package manager alone, before anything of the
   package's own has run; one with none never has the network.  The tests,
   when asked for, run in a container after the build, starting from the
   installed package.  All of them write into the same upper directory.  opam
   installs no depext for tests -- it takes with-test to be false in depext
   filters -- so the tests need no start of their own for depexts. *)
type phase = { suffix : string; network : bool; command : string }

(* Where the build's copy of the repository is mounted, below. *)
let repo_in_container = "/home/opam/.opam/repo/default"

let build ~t ~temp_dir ~depexts build_log pkg ordered_hashes =
  let config = t.config in
  let os_key = Config.os_key ~config in
  let lowerdir = Path.(temp_dir / "lower") in
  let upperdir = Path.(temp_dir / "fs") in
  let workdir = Path.(temp_dir / "work") in
  let rootfsdir = Path.(temp_dir / "rootfs") in
  let () = List.iter Os.mkdir [ lowerdir; upperdir; workdir; rootfsdir ] in
  let phases =
    match config.build_command with
    | Some { run; network } -> [ { suffix = ""; network; command = "cd src && " ^ run } ]
    | None ->
        let command ?reinstall ?depexts_only ~with_test () =
          String.concat " && " (Build_command.for_package ~config ?reinstall ?depexts_only ~with_test pkg)
        in
        let depexts =
          if OpamSysPkg.Set.is_empty depexts then []
          else [ { suffix = "-depexts"; network = true; command = command ~depexts_only:true ~with_test:false () } ]
        and tests =
          if Build_command.tests_requested ~config pkg then
            [ { suffix = "-test"; network = false; command = command ~reinstall:true ~with_test:true () } ]
          else []
        in
        depexts @ [ { suffix = ""; network = false; command = command ~with_test:false () } ] @ tests
  in
  let () =
    if Option.is_none config.build_command then
      Source_stage.stage ~config ~repo:Path.(temp_dir / "opam-repository") ~in_container:("file://" ^ repo_in_container ^ "/cache") ~log:build_log pkg
  in
  (* Reversed: ordered_hashes runs outwards from the package, and a layer has
     to go on after the ones it was built on top of. *)
  let () = Os.merge_layers ~markers:true ~layers:(List.rev_map (fun hash -> Path.(config.dir / os_key / hash / "fs")) ordered_hashes) ~target:lowerdir () in
  (* Only one layer's dpkg status survives the merge above, so opam reports the
     depexts installed by the others as no longer found.  Write the union of
     them over it, in the merged lower layer, which is discarded with the rest
     of the build. *)
  let () =
    let status = "var/lib/dpkg/status" in
    let existing dir = let file = Path.(dir / status) in if Sys.file_exists file then Some file else None in
    let layer_files = List.filter_map (fun hash -> existing Path.(config.dir / os_key / hash / "fs")) ordered_hashes in
    if layer_files <> [] then begin
      (* An RPM base has no dpkg status, though a layer may still have one
         (a dependency that installs the dpkg package). *)
      let base_file = Option.to_list (existing Path.(config.dir / os_key / "base" / "fs")) in
      let contents = List.map Os.read_from_file (layer_files @ base_file) in
      let merged = Path.(temp_dir / "dpkg-status") in
      let target = Path.(lowerdir / status) in
      let () = Os.write_to_file merged (Dpkg.union contents) in
      (* The copy in lowerdir is hardlinked to the layer's own, so replace it
         rather than write through it. *)
      let _ = Os.sudo [ "mkdir"; "-p"; Filename.dirname target ] in
      let _ = Os.sudo [ "rm"; "-f"; target ] in
      let _ = Os.sudo [ "cp"; merged; target ] in
      ()
    end
  in
  let () =
    let packages_dir = Path.(lowerdir / "home" / "opam" / ".opam" / "default" / ".opam-switch" / "packages") in
    let state_file = Path.(upperdir / "home" / "opam" / ".opam" / "default" / ".opam-switch" / "switch-state") in
    if Sys.file_exists packages_dir then Opamh.dump_state packages_dir state_file
  in
  let () =
    let home_dir = Path.(upperdir / "home" / "opam") in
    if Sys.file_exists home_dir then ignore (Os.sudo [ "chown"; "-R"; string_of_int t.uid ^ ":" ^ string_of_int t.gid; home_dir ])
  in
  let etc_hosts = Path.(temp_dir / "hosts") in
  let () = Os.write_to_file etc_hosts ("127.0.0.1 localhost " ^ hostname) in
  let ld = "lowerdir=" ^ String.concat ":" [ lowerdir; Path.(config.dir / os_key / "base" / "fs") ] in
  let ud = "upperdir=" ^ upperdir in
  let wd = "workdir=" ^ workdir in
  let _ = Os.sudo [ "mount"; "-t"; "overlay"; "overlay"; rootfsdir; "-o"; String.concat "," [ ld; ud; wd ] ] in
  Cleanup.with_resource (mount rootfsdir) @@ fun () ->
  let mounts =
    [
      { Mount.ty = "bind"; src = Path.(temp_dir / "opam-repository"); dst = repo_in_container; options = [ "ro"; "rbind"; "rprivate" ] };
      { ty = "bind"; src = etc_hosts; dst = "/etc/hosts"; options = [ "ro"; "rbind"; "rprivate" ] };
    ]
  in
  let mounts =
    match config.directory with
    | None -> mounts
    | Some src -> mounts @ [ { ty = "bind"; src; dst = "/home/opam/src"; options = [ "rw"; "rbind"; "rprivate" ] } ]
  in
  (* Show the output as it happens for the command the user asked for, since
     that is the one they are waiting on.  A dependency layer is someone else's
     package being compiled, so it only speaks up when asked with --log. *)
  let tee = Option.is_some config.build_command || config.log in
  let run_phase ~append { suffix; network; command } =
    (* The trailing command keeps the shell as PID 1: bash execs a lone simple
       command rather than forking it, which would leave the package's own
       build as PID 1.  PID 1 is the only thing that reaps the orphans a test
       leaves behind, and a zombie still answers kill (pid, 0), so a suite that
       kills a process group and waits for it to go sees it stay alive. *)
    let argv = [ "/usr/bin/env"; "bash"; "-c"; command ^ "\nexit $?" ] in
    let config_runc = make ~root:rootfsdir ~cwd:"/home/opam" ~argv ~hostname ~uid:t.uid ~gid:t.gid ~env:(env ~config) ~mounts ~network in
    let () = Os.write_to_file Path.(temp_dir / "config.json") (Yojson.Safe.pretty_to_string config_runc) in
    (* A name per phase, so one left behind is not taken for the other. *)
    let container = Filename.basename temp_dir ^ suffix in
    Cleanup.with_resource (runc_container container) @@ fun () ->
    Os.sudo ?stdin:(container_stdin ()) ~stdout:build_log ~stderr:build_log ~tee ~append [ "runc"; "run"; "-b"; temp_dir; container ]
  in
  (* Stop at the first failure and report it: testing after a failed install
     would only bury it.  Every phase appends once the log exists -- staging
     the sources may have started it -- so the log is the whole build rather
     than its last part. *)
  let result =
    phases
    |> List.mapi (fun index phase -> (index > 0 || Sys.file_exists build_log, phase))
    |> List.find_map (fun (append, phase) -> match run_phase ~append phase with 0 -> None | code -> Some code)
    |> Option.value ~default:0
  in
  (* Unmount before the rm below, or rm would delete through the overlay. *)
  let _ = Os.sudo [ "umount"; rootfsdir ] in
  let _ =
    Os.sudo
      [
        "rm";
        "-rf";
        lowerdir;
        workdir;
        rootfsdir;
        Path.(upperdir / "tmp");
        Path.(upperdir / "home" / "opam" / ".opam" / "download-cache");
        Path.(upperdir / "home" / "opam" / ".opam" / "default" / ".opam-switch" / "sources");
        Path.(upperdir / "home" / "opam" / ".opam" / "default" / ".opam-switch" / "build");
        Path.(upperdir / "home" / "opam" / ".opam" / "default" / ".opam-switch" / "packages" / "cache");
      ]
  in
  let _ = Os.sudo [ "sh"; "-c"; ("rm -f " ^ Path.(upperdir / "home" / "opam" / ".opam" / "repo" / "state-*.cache")) ] in
  result
