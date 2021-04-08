#!/bin/sh
pushd ~/.dotfiles
home-manager switch -f ./users/nixypanda/home.nix
popd
