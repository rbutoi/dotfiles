# Local MacBook Pro + remote Mac Studio inference endpoints (managed by ~/dev/mac-infra).
test -d ~/dev/mac-infra/bin; and fish_add_path -g ~/dev/mac-infra/bin
set -gx LOCAL_LLM_URL "http://127.0.0.1:8080/v1"
set -gx STUDIO_LLM_URL "http://radus-mac-studio.local:8453/v1"
set -gx STUDIO_LLM_TS_URL "http://radus-mac-studio.myth-torino.ts.net:8453/v1"
