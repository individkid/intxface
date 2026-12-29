./shareC <<'HERE'
Str(hello ok again)
Valve(tag:Buffertyp:Str(Str)str:Str(one))
Valve(tag:Combineexp[0]:$(#1)exp[1]:$(#0)exp[2]:$(@one)num:1dep[0]:Str(one))
Valve(tag:Fanoutsiz:1dst[0]:Str(_)typ:Str(Str)str:Str(hop))
HERE
