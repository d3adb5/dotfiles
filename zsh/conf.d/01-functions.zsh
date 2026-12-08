
# startx takes the first display with no lock file or socket, and a crashed
# Xorg leaves both behind, so the next startx lands on :1 while every tmux
# pane still says :0. Clear what dead servers left, so X comes back on :0.
# After X exits, save-crash.sh keeps the GPU and Xorg core dumps if it crashed.
startx() {
  local lock pid ret start=$(date +%s)
  for lock in /tmp/.X*-lock(N); do
    pid=${$(<$lock)// /}
    [[ -r /proc/$pid/comm && $(</proc/$pid/comm) == Xorg ]] && continue
    rm -f -- $lock /tmp/.X11-unix/X${${lock#/tmp/.X}%-lock}
  done
  command startx "$@"
  ret=$?
  [[ -x ~/other/xorg-debug/save-crash.sh ]] && ~/other/xorg-debug/save-crash.sh @$start $ret
  return $ret
}
