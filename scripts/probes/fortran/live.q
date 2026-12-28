/ see live.f90
L:`$":",(first system"pwd"),"/",getenv`LIB; born:L 2:(`born;1); move:L 2:(`move;1); fp:L 2:(`print_of;1);
go:{[r;c;s;n] born "i"$(r;c); system"S 7"; ins:{[c;x] "i"$0=c?25}[c] each til n; m:"i"$s; move each m,/:2#ins; t:.z.p; o:move each m,/:2_ins;
  -1 (string r)," x ",(string c),", ",(string s)," steps: ",(string 0.01*floor 100*("j"$.z.p-t)%1e6*n-2)," ms a move, called from q; energy and fingerprint ",.Q.s1 fp 0;};
go[5;44;15;200]; go[100;108;231;60]; go[100;1000;232;30]; if["liblive_gpu"~getenv`LIB; go[16;60000;36;12]; go[200;200;464;20]];
exit 0
