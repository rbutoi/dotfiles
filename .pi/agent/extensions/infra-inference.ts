// pi providers for the inference endpoints managed in ~/dev/infra.
//
// Why an extension and not models.json: pi needs a full model list per custom provider, and the
// servers already publish theirs at GET /v1/models. Fetching it here means a model swapped in
// ~/dev/infra shows up in pi with nothing to edit, and the Studio's real context window
// (`meta.n_ctx`) is used rather than a number copied by hand.
//
// Endpoints come from the same variables as the fish profile (conf.d/inference.fish) and fall back
// to the same defaults. The Studio key is read from ~/.config/infra/studio-key, never from the
// environment: a pi launched outside fish would not have the variable.
//
// A host that does not answer within six seconds is skipped, so an away Studio delays startup by
// at most that long (a stopped laptop service refuses at once). The limit is that long because a
// `.local` name can take over two seconds to resolve inside pi, which dropped the Studio at 2s.
// Run /reload once a skipped host is back.

import { readFileSync } from "node:fs";
import { homedir } from "node:os";
import { join } from "node:path";
import type { ExtensionAPI } from "@earendil-works/pi-coding-agent";

interface ServedModel {
  id: string;
  meta?: { n_ctx?: number };
  architecture?: { input_modalities?: string[] };
}

interface Endpoint {
  provider: string;
  name: string;
  urls: string[];
  apiKey: string;
}

const FALLBACK_CONTEXT = 65536;
const MAX_OUTPUT = 16384;

function studioKey(): string {
  try {
    return readFileSync(join(homedir(), ".config/infra/studio-key"), "utf8").trim();
  } catch {
    return "none";
  }
}

async function listModels(urls: string[], apiKey: string) {
  for (const url of urls) {
    try {
      const response = await fetch(`${url}/models`, {
        headers: { Authorization: `Bearer ${apiKey}` },
        signal: AbortSignal.timeout(6000),
      });
      if (!response.ok) continue;
      const payload = (await response.json()) as { data: ServedModel[] };
      return { url, models: payload.data };
    } catch {
      // Unreachable on this URL; try the next one.
    }
  }
  return undefined;
}

export default async function (pi: ExtensionAPI) {
  const env = process.env;
  const endpoints: Endpoint[] = [
    {
      provider: "local-mlx",
      name: "MLX (local)",
      urls: [env.LOCAL_LLM_URL ?? "http://127.0.0.1:8080/v1"],
      apiKey: "local",
    },
    {
      provider: "mac-studio",
      name: "BaseRT / Superfluid (Mac Studio)",
      // LAN first, then Tailscale, as `llmctl query --studio` does.
      urls: [
        env.STUDIO_LLM_URL ?? "http://radus-mac-studio.local:8453/v1",
        env.STUDIO_LLM_TS_URL ?? "http://radus-mac-studio.myth-torino.ts.net:8453/v1",
      ],
      apiKey: studioKey(),
    },
  ];

  await Promise.all(
    endpoints.map(async (endpoint) => {
      const found = await listModels(endpoint.urls, endpoint.apiKey);
      if (!found || found.models.length === 0) return;

      pi.registerProvider(endpoint.provider, {
        name: endpoint.name,
        baseUrl: found.url,
        apiKey: endpoint.apiKey,
        api: "openai-completions",
        // These servers implement the plain chat-completions subset only.
        compat: {
          supportsDeveloperRole: false,
          supportsStore: false,
          supportsReasoningEffort: false,
        },
        models: found.models.map((model) => {
          const contextWindow = model.meta?.n_ctx ?? FALLBACK_CONTEXT;
          const image = model.architecture?.input_modalities?.includes("image");
          return {
            id: model.id,
            name: model.id.split("/").pop() ?? model.id,
            reasoning: false,
            input: image ? ["text", "image"] : ["text"],
            cost: { input: 0, output: 0, cacheRead: 0, cacheWrite: 0 },
            contextWindow,
            maxTokens: Math.min(MAX_OUTPUT, Math.floor(contextWindow / 2)),
          };
        }),
      });
    }),
  );
}
