  $ export GIT_AUTHOR_NAME="Romain Calascibetta"
  $ export GIT_AUTHOR_EMAIL="din@osau.re"
  $ export GIT_COMMITTER_NAME="Romain Calascibetta"
  $ export GIT_COMMITTER_EMAIL="din@osau.re"
  $ export GIT_AUTHOR_DATE="1796292697 +0200"
  $ export GIT_COMMITTER_DATE="1796292697 +0200"
  $ export MGIT_DATE=1796292697
  $ git init -q --bare repo.git 2> /dev/null
  $ git -C repo.git symbolic-ref HEAD refs/heads/main
  $ git daemon --base-path=. --export-all --enable=receive-pack --reuseaddr --pid-file=pid --detach
  $ export REMOTE=git://localhost/repo#main

  $ mgit create disk.img --size=4MiB
  $ echo 'Mgit rocks!' | mgit set -r $REMOTE disk.img /foo -
  486ec00ad3d3cca92981ea9dbb1382ec7df437d8
  $ mgit pull disk.img -r $REMOTE
  $ mgit get disk.img /foo
  Mgit rocks!
  $ mgit remove -r $REMOTE disk.img /foo
  b73cac66eaeaa3173929d7242b9031982f2a4363
  $ mgit pull disk.img -r $REMOTE
  $ mgit get disk.img /foo
  mgit: /foo not found
  [124]

  $ kill $(cat pid)
