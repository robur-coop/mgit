  $ export GIT_AUTHOR_NAME="dinosaure"
  $ export GIT_AUTHOR_EMAIL="din@osau.re"
  $ export GIT_COMMITTER_NAME="dinosaure"
  $ export GIT_COMMITTER_EMAIL="din@osau.re"
  $ export MGIT_DATE=1790673137
  $ commit() {
  >   export GIT_AUTHOR_DATE="$2 +0200"
  >   export GIT_COMMITTER_DATE="$2 +0200"
  >   echo $1 > $1; git add $1; git commit -q -m "$1"
  > }
  $ merge() {
  >   export GIT_AUTHOR_DATE="$2 +0200"
  >   export GIT_COMMITTER_DATE="$2 +0200"
  >   git merge -q --no-edit $1
  > }

  $ mkdir simple
  $ cd simple
  $ git init -q 2> /dev/null
  $ git checkout -b main -q
  $ commit a 1790673100
  $ commit b 1790673200
  $ git checkout -q -b dev
  $ commit d1 1790673300
  $ git checkout -q main
  $ commit c 1790673400
  $ git checkout -q -b feat
  $ commit f1 1790673500
  $ commit f2 1790673600
  $ git checkout -q main
  $ merge dev 1790673700
  $ commit e 1790673800
  $ merge feat 1790673900
  $ commit z 1790674000
  $ cd ..
  $ git daemon --base-path=. --export-all --reuseaddr --pid-file=pid --detach
  $ touch git-daemon-export-ok

  $ mgit create --size=4MiB shallow.img
  $ mgit pull shallow.img --remote git://localhost/simple#main > /dev/null
  $ mgit log shallow.img
  2026-09-29 11:26 dinosaure          ● z

  $ mgit create --size=4MiB disk.img
  $ mgit pull disk.img --depth=0 --remote git://localhost/simple#main > /dev/null
  $ mgit log --depth=0 disk.img
  2026-09-29 11:26 dinosaure          ● z
  2026-09-29 11:25 dinosaure          ◎─┐ Merge branch 'feat'
  2026-09-29 11:23 dinosaure          ● │ e
  2026-09-29 11:21 dinosaure          ◎─┼─┐ Merge branch 'dev'
  2026-09-29 11:20 dinosaure          │ ● │ f2
  2026-09-29 11:18 dinosaure          │ ● │ f1
  2026-09-29 11:16 dinosaure          ●─┘ │ c
  2026-09-29 11:15 dinosaure          │   ● d1
  2026-09-29 11:13 dinosaure          ●───┘ b
  2026-09-29 11:11 dinosaure          ● a

  $ mgit create --size=4MiB empty.img
  $ mgit log empty.img
  mgit: No commit from the given block-device
  [124]

  $ kill $(cat pid)
