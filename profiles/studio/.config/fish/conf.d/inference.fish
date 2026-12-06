# Mac Studio inference environment (managed by ~/dev/infra).
test -d ~/dev/infra/bin; and fish_add_path -g ~/dev/infra/bin
set -gx LOCAL_LLM_URL "http://127.0.0.1:8453/v1"
set -gx MLX_MODELS_DIR "/Volumes/the thinger/ai-models/mlx-models"
