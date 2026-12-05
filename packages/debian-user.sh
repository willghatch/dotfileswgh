#!/usr/bin/env bash

## Echo packages for consumption by apt-get install

i(){
    apt-get install $@
}

i git
i vim
i emacs-nox
i zsh
i tmux
i curl
i dnsutils
i python3
i htop

