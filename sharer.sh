./shareC <<'HERE'
Str(hello ok again)
Valve(tag:Used(Buffer)typ:Str(Str)str:Str(one))
Valve(tag:Used(Combine)exp[0]:$(#1)exp[1]:$(#0)exp[2]:$(@one)num:1dep[0]:Str(one))
HERE
