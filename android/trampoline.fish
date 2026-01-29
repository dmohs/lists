#!/usr/bin/fish

if test -z $TOOLBOX_PATH
  exec toolbox run (status filename) $argv
end

exec $argv