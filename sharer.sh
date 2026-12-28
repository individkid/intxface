./shareC <<'HERE'
Str(hello ok again)
Valve(tag:Buffertyp:Str(Str)str:Str(one))
Valve(tag:Combineexp[0]:$(#1)exp[1]:$(#0)exp[2]:$(@one)num:1dep[0]:Str(one))
HERE
