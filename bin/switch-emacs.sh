#!/bin/bash
# switch-emacs.sh
# Updated : 2026-12-01
# GUI 版と TTY 版の Emacs を切り替える。TTY 版が動いていれば GUI 版を、GUI 版が動いていれば TTY 版を起動する。
# どちらも動いていなければ GUI 版を起動する。止める処理は各起動スクリプトの先頭にある。
# 使われている場所: xfce4 キーボードショートカット Alt+E（Makefile の switch-emacs）

if ps -C emacs -o args= | grep -q -- '-nw'; then
  exec emacs-start.sh
elif pgrep -x emacs > /dev/null; then
  exec emacs-nw-start.sh
else
  exec emacs-start.sh
fi
