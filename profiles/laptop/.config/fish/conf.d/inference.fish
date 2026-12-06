# Local MacBook Pro + remote Mac Studio inference endpoints (managed by ~/dev/infra).
test -d ~/dev/infra/bin; and fish_add_path -g ~/dev/infra/bin
set -gx LOCAL_LLM_URL "http://127.0.0.1:8080/v1"
# The Studio's Ethernet address, not radus-mac-studio.local: the name lists link-local IPv6 addresses
# first, and Node-based clients (opencode, pi) wait about 500ms on them. Keep it reserved in the router.
set -gx STUDIO_LLM_URL "http://192.168.1.39:8453/v1"
set -gx STUDIO_LLM_TS_URL "http://radus-mac-studio.myth-torino.ts.net:8453/v1"
if test -r ~/.config/infra/studio-key
    set -gx STUDIO_LLM_API_KEY (string trim -- (cat ~/.config/infra/studio-key))
end
