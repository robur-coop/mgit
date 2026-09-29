open Cmdliner

let default =
  let open Term in
  ret (const (`Help (`Pager, None)))

let example_ssh =
  {sh|#!/bin/sh
while [ \$# -gt 0 ]; do
  case "\$1" in
    # mgit can use [-o SendEnv=GIT_PROTOCOL]
    -o) OPT="-o \$2"; shift 2;;
    # mgit can specify the port
    -p) PORT="-p \$2"; shift 2;;
    *) break ;;
  esac
done
HOST=\$1
shift
ssh \$CTL \$PORT -i my_special_id \$HOST \$*|sh}

let () =
  let doc =
    "A tool to manipulate a Git repository as a block device in OCaml."
  in
  let man =
    [
      `P
        "Typically, a Git repository consists of the repository's contents, \
         along with a $(i,.git) subfolder that the Git tool can manipulate. \
         With $(tname), the aim is to create an image file containing all the \
         information relating to your Git repository and to be able to extract \
         its current contents from it. It is therefore no longer a matter of \
         working with a folder containing a $(i,.git) subfolder, but rather of \
         working with a single file containing everything necessary and \
         representing your Git repository."
    ; `P
        "The advantage of this approach is that it allows us to reuse this \
         method of representing the Git repository as a $(i,block-device) - \
         that is, a persistent memory area whose contents can be accessed (and \
         modified) page by page, just like a hard disk."
    ; `P
        "This allows us to mount such a file as an image on a unikernel so \
         that the latter can manipulate your Git repository without needing to \
         know what a file system is (which is necessary to understand the \
         contents of your Git repository and the $(i,.git) subfolder)."
    ; `P
        "The $(tname) tool is therefore a tool for manipulating this file \
         (which is your Git repository) in order to add, modify or delete \
         files. You can also create, modify or delete branches and synchronise \
         with other Git repositories."; `S "USAGE"
    ; `P
        "Here is a simple example of using $(tname) to show how you can modify \
         a remote repository without going through the whole process (git \
         clone, git add, git commit) on a folder, but directly from your \
         $(i,block-device). We assume that your SSH client is correctly \
         configured to authenticate you on the chosen repository."
    ; `Pre
        "\\$ mgit create --size=10MiB disk.img\n\
         \\$ mgit pull disk.img -r git@remote:user/repo.git\n\
         \\$ echo 'Hello World!' | mgit set disk.img -r \\\\\n\
        \  git@remote:user/repo.git /mgit.txt -"
    ; `P
        "In this example, we create a file called $(b,disk.img) which will \
         contain our repository $(b,git@remote:user/repo.git) (the size may \
         depend on your repository). Next, we synchronise our \
         $(i,block-device) with our repository. Finally, we add a file called \
         $(b,mgit.txt) to the repository, and it will be automatically pushed \
         to your remote repository."; `S "PROTOCOLS"
    ; `P
        "With regard to communication with remote repositories for $(b,pull) \
         or $(b,push), $(tname) offers several protocols, such as SSH or HTTP."
    ; `P
        "In the case of SSH, $(tname) uses your $(b,ssh) client directly, but \
         you can modify the command to use via $(b,MGIT_SSH) (if you wish to \
         add more options or use a different program). For example, you could \
         write a script to specify a particular SSH key when $(tname) wants to \
         synchronise with a remote Git repository."; `Pre example_ssh
    ; `Pre "\\$ MGIT_SSH=my_special_script.sh mgit ..."
    ; `P
        "As for HTTP, $(tname) uses its own OCaml implementation of HTTP as \
         well as its own OCaml implementation of TLS. There is therefore a \
         whole range of options for controlling DNS resolution (which, by \
         default, uses the resolution provided by the system) as well as the \
         certificates we should accept (and authorise certain ones that are \
         not part of the Network Security Service). The $(b,--nameserver) and \
         $(b,--authenticator) options are undoubtedly the most interesting."
    ]
  in
  let info = Cmd.info "mgit" ~doc ~man ~envs:[ Mgit_cli.ssh; Mgit_cli.date ] in
  let cmd =
    Cmd.group ~default info
      [
        Mgit_create.cmd; Mgit_set.cmd; Mgit_get.cmd; Mgit_head.cmd
      ; Mgit_list.cmd; Mgit_bundle.cmd; Mgit_gc.cmd; Mgit_repl.cmd
      ; Mgit_pull.cmd; Mgit_branches.cmd; Mgit_pack.cmd; Mgit_checkout.cmd
      ; Mgit_expand.cmd; Mgit_remove.cmd; Mgit_log.cmd
      ]
  in
  Cmd.(exit (eval cmd))
