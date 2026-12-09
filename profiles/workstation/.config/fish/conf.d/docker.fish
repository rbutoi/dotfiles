# Point every docker client at ~/.rd/ondemand.sock, a socket launchd keeps open that starts
# Rancher Desktop on the first connection and forwards to the real daemon socket
# (github.com/rbutoi/rancher-ondemand, which also quits Rancher again once it has been idle).
# A stopped Rancher then makes `docker` wait for it to boot instead of failing with
# `no such file or directory`.
#
# DOCKER_HOST outranks `docker context` for every client that inherits it, and a client that does
# not (a process not started from fish) uses the context, which is the real socket and does not
# start Rancher. Clients that ignore contexts and default to /var/run/docker.sock, which does not
# exist here, are the reason a variable is needed at all: act is one, and ~/.actrc has the rest.
# If the engine ever changes, update or remove this line; switching contexts alone will not.
set -gx DOCKER_HOST unix://$HOME/.rd/ondemand.sock
