#!/bin/bash
#TEMP=$(fpm run getargs --profile debug --flag='-g -fbacktrace -frecursive -fcheck=all -ffpe-trap=invalid,zero,overflow' -- "$@" <<'EOF'
################################################################################
TEMP=$(getargs "$@" <<'EOF'
-l F --string:s "this is my answer" -p 10,20,30
.help
NAME
  An example input file. The first line is the prototype
  command and is required. The remainder is the help text
.help l
   -l  This is a logical parameter that can have the Boolean
       value T or F.

.help string
   --string
             use this string to provide a title
.help p
   -p        provide the x,y and z values of a point in space
EOF
)
################################################################################
rc=$?
if (( rc != 0 )); then
   [[ -n "$TEMP" ]] && printf '%s\n' "$TEMP"
   exit $(( rc == 2 ? 0 : rc ))
fi
echo "TEMP=$TEMP"
eval "$TEMP"
unset TEMP rc

echo "l=$l"
echo "string=$string"
echo "p=(${p[*]})"
echo "unnamed=(${unnamed[*]})"

exit
