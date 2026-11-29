#!/bin/bash
# /usr/local/bin/emacs-start.sh
# Updated : 2026-11-29
# 外部モニターがあれば x=1920 に最大化して起動する。なければ内蔵画面で起動する。
# 使われている場所:
# - .autostart.sh: ログイン時に Emacs を起動する
# - emacsclient.desktop: emacsclient の --alternate-editor。サーバーがないとき起動する
# - bin/emacs-toggle: ウィンドウがなければ起動する
# - .emacs.d/inits/80-hydra-navication.el の my-restart-emacs: 終了後に起動し直す
# - bin/power-menu.sh: 実行中の Emacs プロセスを探す条件に名前を使う
# - Makefile の autostart: make emacs-start で /usr/local/bin にリンクを張る
# 詳細は bin/README.md を参照

pkill -x emacs
# pkill は終了を待たないので、止めた側の終了を待ってから起動する。
# TTY 版は終了が瞬時なので、GUI 版側のこの待ちは実質ゼロ。GUI 版を止める側の待ちは emacs-nw-start.sh の zsh 内にある
while pgrep -x emacs > /dev/null; do sleep 0.1; done

if xrandr --listmonitors | grep -q '^ 1:'; then
  exec zsh -ic "/usr/local/bin/emacs --maximized --geometry=+1920+0"
else
  exec zsh -ic "/usr/local/bin/emacs --maximized"
fi
