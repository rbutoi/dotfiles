# Docker daemon endpoint for every docker client, including the ones that ignore `docker context`.
#
# The engine is Rancher Desktop, whose host-side socket is ~/.rd/docker.sock, and it is not always
# running: rancher-idle-quit.py quits it when nothing has used it for a while. This points
# clients at ~/.rd/ondemand.sock instead, a socket launchd keeps open for
# (dev.radu.rancher-ondemand), whose first connection starts Rancher and forwards to the real
# socket once the daemon answers. So `docker ps` against a stopped Rancher waits about 20 seconds
# and then works, where the real socket gives `no such file or directory`.
#
# Tools that speak the Docker API without reading contexts fall back to a hardcoded
# /var/run/docker.sock, which does not exist on this host (creating it is Rancher's
# "Administrative Access", whose privileged helper cannot be authorized: `rdctl list-settings`
# reports adminAccess true while the symlink stays absent). act is the tool that forced a
# DOCKER_HOST: without it every job fails in "Set up job" with
# `dial unix /var/run/docker.sock: no such file or directory` while plain `docker` works fine,
# which reads as "the VM is down" when it is running. ~/.actrc documents the rest, including why
# act needs a connect path and a bind-mount path that differ; it only needs this variable to be
# exported, and any socket that reaches the daemon will do.
#
# NOTE: DOCKER_HOST outranks `docker context` for EVERY docker client, so this line, not
# `docker context use`, decides where they all connect. A client that does not inherit it (a
# process not started from fish) uses the context instead, which is the real socket and does not
# start Rancher. If the engine ever changes (colima, Docker Desktop, a remote host), update or
# remove it here; switching contexts alone will silently have no effect.
set -gx DOCKER_HOST unix://$HOME/.rd/ondemand.sock
