// pi providers for the inference endpoints managed in ~/dev/infra.
//
// Why an extension and not models.json: pi needs a full model list per custom provider, and the
// servers already publish theirs at GET /v1/models. Fetching it here means a model swapped in
// ~/dev/infra shows up in pi with nothing to edit, and the Studio's real context window
// (`meta.n_ctx`) is used rather than a number copied by hand.
//
// Endpoints and key files come from ~/.config/infra/endpoints.json, which `llmctl clients` writes
// from ~/dev/infra/hosts/*.toml. The Studio key is read from the file it names, never from the
// environment (see AGENTS.md).
//
// A host that does not answer within six seconds is skipped, so an away Studio delays startup by
// at most that long (a stopped laptop service refuses at once). A cold `.local` lookup can take
// over two seconds inside pi, so a shorter limit would drop a host that is up. Run /reload once a
// skipped host is back.

import { existsSync, readFileSync } from "node:fs";
import { homedir } from "node:os";
import { join } from "node:path";
import type { ExtensionAPI } from "@earendil-works/pi-coding-agent";

interface ServedModel {
  id: string;
  meta?: { n_ctx?: number };
  architecture?: { input_modalities?: string[] };
}

interface Endpoint {
  name: string;
  urls: string[];
  keyFile: string | null;
  context: number; // the window to assume when a server doesn't report one
  maxOutput: number;
}

const ENDPOINTS = join(homedir(), ".config/infra/endpoints.json");

function readEndpoints(): Record<string, Endpoint> {
  if (!existsSync(ENDPOINTS)) {
    console.warn(`infra-inference: ${ENDPOINTS} is missing; run \`llmctl clients\` in ~/dev/infra`);
    return {};
  }
  return JSON.parse(readFileSync(ENDPOINTS, "utf8"));
}

function apiKey(keyFile: string | null): string {
  if (!keyFile) return "local";
  try {
    return readFileSync(keyFile, "utf8").trim();
  } catch {
    return "none";
  }
}

// `urls` are in order of preference. Each attempt starts 300 ms after the one before it, so a
// reachable first URL wins without waiting out a hung one, and an away Studio falls through to
// Tailscale after 300 ms and not after the first URL's timeout.
// The opencode plugin (~/.config/opencode/plugins/infra-inference.ts) runs the same race; keep the two alike.
async function listModels(urls: string[], apiKey: string) {
  const losers = new AbortController();
  const attempt = async (url: string, delayMs: number) => {
    await new Promise((resolve) => setTimeout(resolve, delayMs));
    const response = await fetch(`${url}/models`, {
      headers: { Authorization: `Bearer ${apiKey}` },
      signal: AbortSignal.any([losers.signal, AbortSignal.timeout(6000)]),
    });
    if (!response.ok) throw new Error(`${url}: ${response.status}`);
    const payload = (await response.json()) as { data: ServedModel[] };
    return { url, models: payload.data };
  };
  try {
    return await Promise.any(urls.map((url, i) => attempt(url, i * 300)));
  } catch {
    return undefined; // no URL answered
  } finally {
    losers.abort();
  }
}

export default async function (pi: ExtensionAPI) {
  await Promise.all(
    Object.entries(readEndpoints()).map(async ([provider, endpoint]) => {
      const key = apiKey(endpoint.keyFile);
      const found = await listModels(endpoint.urls, key);
      if (!found || found.models.length === 0) return;

      pi.registerProvider(provider, {
        name: endpoint.name,
        baseUrl: found.url,
        apiKey: key,
        api: "openai-completions",
        // These servers implement the plain chat-completions subset only.
        compat: {
          supportsDeveloperRole: false,
          supportsStore: false,
          supportsReasoningEffort: false,
        },
        models: found.models.map((model) => {
          const contextWindow = model.meta?.n_ctx ?? endpoint.context;
          const image = model.architecture?.input_modalities?.includes("image");
          return {
            id: model.id,
            name: model.id.split("/").pop() ?? model.id,
            reasoning: false,
            input: image ? ["text", "image"] : ["text"],
            cost: { input: 0, output: 0, cacheRead: 0, cacheWrite: 0 },
            contextWindow,
            maxTokens: Math.min(endpoint.maxOutput, Math.floor(contextWindow / 2)),
          };
        }),
      });
    }),
  );
}
