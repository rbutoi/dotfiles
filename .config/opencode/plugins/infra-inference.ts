// Registers the inference hosts in ~/.config/infra/endpoints.json as opencode providers.
//
// `llmctl clients` (~/dev/infra) writes that file from hosts/*.toml, and the pi extension reads the
// same file, so a URL, model or context window is edited in one place. A plugin and not a generated
// opencode.json because opencode's config can't reference another file for a provider block: `{file:}`
// substitutes into JSON strings only. This stays a tracked file, and the generated data stays in
// ~/.config/infra.
//
// Each endpoint lists URLs in preference order (LAN, then Tailscale). One of them is chosen when
// opencode starts: the first to answer `GET /models`, with later URLs started 300 ms apart so a
// healthy first URL wins without waiting on the rest. The race is the pi extension's, minus its
// model list (~/.pi/agent/extensions/infra-inference.ts); keep the two alike. If none answers
// (the host is off), the first URL is registered anyway and the failure shows when it is used.
import { Plugin, Provider, Model } from "@opencode/plugin"
import { readFileSync } from "node:fs"
import { homedir } from "node:os"

type ModelSpec = { id: string; name: string; inputs: string[] }

type Endpoint = {
  name: string
  urls: string[]
  keyFile: string | null
  context: number
  maxOutput: number
  model: ModelSpec
  models?: ModelSpec[]
  own?: boolean
  reasoningField?: string // the response field the server streams its reasoning in
}

const STAGGER_MS = 300
// Zscaler routes home LAN traffic on the work laptop, so give LAN probes >=5s (matches pi).
const PROBE_TIMEOUT_MS = 6000

async function firstReachable(urls: string[], headers: Record<string, string>): Promise<string> {
  const losers = new AbortController()
  const probe = async (url: string, delay: number) => {
    await new Promise((resolve) => setTimeout(resolve, delay))
    const res = await fetch(`${url}/models`, {
      headers,
      signal: AbortSignal.any([losers.signal, AbortSignal.timeout(PROBE_TIMEOUT_MS)]),
    })
    if (!res.ok) throw new Error(`${url}: ${res.status}`)
    return url
  }
  try {
    return await Promise.any(urls.map((url, i) => probe(url, i * STAGGER_MS)))
  } catch {
    return urls[0]
  } finally {
    losers.abort() // a later URL must not be asked once an earlier one has answered
  }
}

export default Plugin.define({
  id: "infra-inference",
  async setup(ctx) {
    let endpoints: Record<string, Endpoint>
    try {
      endpoints = JSON.parse(readFileSync(`${homedir()}/.config/infra/endpoints.json`, "utf8"))
    } catch {
      return // no endpoints file on this machine: run `llmctl clients` in ~/dev/infra
    }

    const resolved = await Promise.all(
      Object.entries(endpoints).map(async ([key, ep]) => {
        const apiKey = ep.keyFile ? readFileSync(ep.keyFile, "utf8").trim() : undefined
        const baseURL = await firstReachable(ep.urls, apiKey ? { Authorization: `Bearer ${apiKey}` } : {})
        return { key, ep, apiKey, baseURL }
      }),
    )

    await ctx.provider.transform((editor) => {
      for (const { key, ep, apiKey, baseURL } of resolved) {
        const providerID = Provider.ID.make(key)
        editor.add({
          info: {
            ...Provider.Info.empty(providerID),
            name: ep.name,
            activation: "enabled",
            package: "@opencode/ai/providers/openai-compatible",
            settings: { baseURL, timeout: false, ...(apiKey ? { apiKey } : {}) },
            ...(ep.reasoningField ? { compatibility: { reasoningField: ep.reasoningField } } : {}),
          },
          models: (ep.models?.length ? ep.models : [ep.model]).map((m) => ({
            ...Model.Info.default(providerID, Model.ID.make(m.name)),
            modelID: m.id,
            name: m.name,
            capabilities: { tools: true, input: m.inputs, output: ["text"] },
            limit: { context: ep.context, output: ep.maxOutput },
          })),
        })
      }
    })

    // Start on this machine's own model.
    const own = resolved.find(({ ep }) => ep.own)
    if (own) {
      await ctx.model.transform((editor) => editor.default.set(own.key, own.ep.model.name))
    }
  },
})
