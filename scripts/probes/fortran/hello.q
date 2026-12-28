/ see hello.cuf
f:(`$":",(first system"pwd"),"/hello") 2:(`gputwice;1);
x:"i"$til 10000; -1 "correct: ",string f[x]~2i*x;
s:.z.p; do[200;f x]; -1 "there and back, us: ",string (("j"$.z.p-s)%200000);
exit 0
