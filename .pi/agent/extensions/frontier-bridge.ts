// Pi extension exposing read-only frontier CLI tools (`consult_frontier`, `review_diff`, `hybrid_stats`)
// via ~/dev/infra/mcp/frontier_bridge.py so Pi shares the exact same bridge & usage log as OpenCode.

import { execFile } from "node:child_process";
import { homedir } from "node:os";
import { join } from "node:path";
import { promisify } from "node:util";
import type { ExtensionAPI } from "@earendil-works/pi-coding-agent";

const execFileAsync = promisify(execFile);
const BRIDGE = join(homedir(), "dev/infra/mcp/frontier_bridge.py");

async function callBridge(tool: string, args: Record<string, unknown>, cwd?: string) {
  const { stdout } = await execFileAsync(BRIDGE, ["--call", tool], {
    cwd,
    input: JSON.stringify(args),
    maxBuffer: 4 * 1024 * 1024,
    timeout: 250_000,
  });
  const parsed = JSON.parse(stdout) as { text?: string; conversation_id?: string };
  const text = parsed.conversation_id
    ? `${parsed.text ?? ""}\n\n[conversation_id: ${parsed.conversation_id}]`
    : (parsed.text ?? stdout);
  return { content: [{ type: "text" as const, text }], details: parsed };
}

export default function (pi: ExtensionAPI) {
  pi.registerTool({
    name: "consult_frontier",
    label: "Consult Frontier CLI",
    description:
      "Ask a frontier CLI (agy/claude/codex) in strict read-only mode using a distilled question plus optional file paths and diff.",
    parameters: {
      type: "object",
      properties: {
        question: { type: "string", description: "Distilled architectural or debugging question." },
        cli: { type: "string", enum: ["agy", "claude", "codex"], description: "Frontier CLI (default: agy)." },
        effort: { type: "string", enum: ["low", "medium", "high"], description: "Reasoning effort (default: high)." },
        files: { type: "array", items: { type: "string" }, description: "Relevant file paths (capped at 32 KiB)." },
        diff: { type: "string", description: "Optional git diff excerpt (capped at 24 KiB)." },
        conversation_id: { type: "string", description: "Optional conversation/session ID to continue." },
      },
      required: ["question"],
    } as any,
    async execute(_id, params: any, _signal, _onUpdate, ctx) {
      return callBridge("consult_frontier", { ...params, cwd: params.cwd ?? ctx?.cwd }, ctx?.cwd);
    },
  });

  pi.registerTool({
    name: "review_diff",
    label: "Frontier Diff Review",
    description: "Run a read-only frontier review of the current git diff (bugs, architecture, regressions).",
    parameters: {
      type: "object",
      properties: {
        focus: { type: "string", description: "Specific risk or area to focus on." },
        cli: { type: "string", enum: ["agy", "claude", "codex"], description: "Frontier CLI (default: agy)." },
        staged: { type: "boolean", description: "Review staged (--cached) diff." },
      },
    } as any,
    async execute(_id, params: any, _signal, _onUpdate, ctx) {
      return callBridge("review_diff", { ...params, cwd: params.cwd ?? ctx?.cwd }, ctx?.cwd);
    },
  });

  pi.registerTool({
    name: "hybrid_stats",
    label: "Hybrid Token & Cache Stats",
    description: "Summarize frontier CLI usage logs alongside live Mac Studio oMLX cache and throughput stats.",
    parameters: {
      type: "object",
      properties: {
        days: { type: "integer", description: "Lookback window in days (default: 7)." },
      },
    } as any,
    async execute(_id, params: any) {
      return callBridge("hybrid_stats", params ?? {});
    },
  });
}
