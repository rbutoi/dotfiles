# Local MacBook Pro + remote Mac Studio inference endpoints (managed by ~/dev/infra).
test -d ~/dev/infra/bin; and fish_add_path -g ~/dev/infra/bin
set -gx LOCAL_LLM_URL "http://127.0.0.1:8080/v1"
# The .local name lists link-local IPv6 addresses first, and Node waits about 500ms on them per
# connection. config.fish sets NODE_OPTIONS=--dns-result-order=ipv4first, which removes that for
# Node programs started from fish. If a client that fish doesn't start is slow, use the Studio's
# Ethernet address, 192.168.1.39 (reserved in the router), in its URL instead.
set -gx STUDIO_LLM_URL "http://radus-mac-studio.local:8453/v1"
set -gx STUDIO_LLM_TS_URL "http://radus-mac-studio.myth-torino.ts.net:8453/v1"
if test -r ~/.config/infra/studio-key
    set -gx STUDIO_LLM_API_KEY (string trim -- (cat ~/.config/infra/studio-key))
end
