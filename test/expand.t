  $ export MGIT_DATE=1790353452
  $ head -c 30000 /dev/urandom | base64 > big
  $ mgit create -s 64KiB disk.img
  $ echo a | mgit set disk.img /a.txt - > /dev/null
  $ echo b | mgit set disk.img /b.txt - > /dev/null

  $ mgit set disk.img /big big
  mgit: Zone of the block-device full
  [124]

  $ mgit expand -s 256KiB disk.img
  $ ocaml count.ml disk.img
  262144
  $ mgit list disk.img /
  a.txt
  b.txt
  $ mgit set disk.img /big big > /dev/null
  $ mgit get disk.img /big | cmp - big

  $ mgit expand -s 128KiB disk.img 2> /dev/null
  $ ocaml count.ml disk.img
  262144

  $ echo b2 | mgit set disk.img /b.txt - > /dev/null
  $ truncate -s 1048576 disk.img
  $ mgit expand disk.img
  $ mgit list disk.img /
  a.txt
  b.txt
  big
  $ mgit get disk.img /a.txt
  a
  $ mgit get disk.img /b.txt
  b2
  $ mgit get disk.img /big > expected
  $ diff expected big

  $ mgit expand -s 1000 disk.img
  mgit: The given size is not sector-size aligned (4096)
  [124]
