import { existsSync, readdirSync, readFileSync } from "node:fs";
import { join } from "node:path";
import {
	CONFIG_DIR_NAME,
	getAgentDir,
	parseFrontmatter,
	type ExtensionAPI,
	type ExtensionContext,
} from "@earendil-works/pi-coding-agent";

const STATE = "agent-switcher";
const DEFAULT = "default";
const LEVELS = ["off", "minimal", "low", "medium", "high", "xhigh", "max"] as const;
type Thinking = (typeof LEVELS)[number];
type Defaults = { model?: string; thinking: Thinking };
type Agent = { instructions: string; tools?: string[]; model?: string; thinking?: Thinking };

function loadAgents(ctx: ExtensionContext) {
	const agents = new Map<string, Agent>();
	const dirs = [join(getAgentDir(), "agents")];
	if (ctx.isProjectTrusted()) dirs.push(join(ctx.cwd, CONFIG_DIR_NAME, "agents"));
	for (const dir of dirs) {
		if (!existsSync(dir)) continue;
		for (const file of readdirSync(dir, { withFileTypes: true, recursive: true })) {
			if (!file.isFile() || !file.name.endsWith(".md") || file.name.endsWith(".chain.md")) continue;
			const { frontmatter, body } = parseFrontmatter(readFileSync(join(file.parentPath, file.name), "utf8"));
			const { name, tools, model, thinking } = frontmatter;
			if (typeof name !== "string" || !/^[\w.-]+$/.test(name) || name === DEFAULT || !body.trim()) continue;
			const list = typeof tools === "string" ? tools.split(",") : tools === null ? [] : tools;
			if (list !== undefined && !(Array.isArray(list) && list.every((tool) => typeof tool === "string"))) continue;
			agents.set(name, {
				instructions: body.trim(),
				tools: list?.map((tool: string) => tool.trim()).filter(Boolean),
				model: typeof model === "string" && model !== "inherit" ? model : undefined,
				thinking: LEVELS.find((level) => level === thinking),
			});
		}
	}
	return agents;
}

export default function agentSwitcher(pi: ExtensionAPI) {
	if (process.env.PI_SUBAGENT_CHILD === "1") return;

	let agents = new Map<string, Agent>();
	let selected = DEFAULT;
	let defaults: Defaults | undefined;
	let unrestrictedTools: string[] | undefined;
	let switching = false;
	const active = () => agents.get(selected);
	const updateTools = () => {
		const tools = active()?.tools;
		if (tools) {
			unrestrictedTools ??= pi.getActiveTools();
			pi.setActiveTools(tools);
		} else if (unrestrictedTools) {
			pi.setActiveTools(unrestrictedTools);
			unrestrictedTools = undefined;
		}
	};
	const updateStatus = (ctx: ExtensionContext) => {
		if (ctx.hasUI) ctx.ui.setStatus(STATE, `Agent: ${selected}`);
	};

	const restore = (ctx: ExtensionContext) => {
		const entry = ctx.sessionManager.getBranch().findLast(
			(entry) => entry.type === "custom" && (entry.customType === STATE || entry.customType === "tech-lead"),
		);
		const data = entry?.type === "custom" && entry.customType === STATE ? entry.data : undefined;
		const name = data?.name ?? (entry?.type === "custom" && entry.data === true ? "tech-lead" : DEFAULT);
		selected = agents.has(name) ? name : DEFAULT;
		defaults = selected !== DEFAULT ? data?.defaults : undefined;
		updateStatus(ctx);
	};

	pi.on("session_start", (_event, ctx) => {
		agents = loadAgents(ctx);
		restore(ctx);
	});
	pi.on("session_tree", (_event, ctx) => {
		restore(ctx);
		updateTools();
	});
	pi.on("before_agent_start", (event) => {
		const agent = active();
		if (agent) event.systemPromptOptions.sections.selected_agent = agent.instructions;
		else delete event.systemPromptOptions.sections.selected_agent;
		updateTools();
	});
	pi.on("tool_call", (event) => {
		const tools = active()?.tools;
		if (tools && !tools.includes(event.toolName)) {
			return { block: true, reason: `Agent ${selected} does not allow ${event.toolName}.` };
		}
	});

	const switchAgent = async (input: string, ctx: ExtensionContext) => {
		const names = [DEFAULT, ...Array.from(agents.keys()).sort()];
		const name = input || await ctx.ui.select(`Select agent (current: ${selected})`, names);
		if (!name || name === selected) return;
		if (!names.includes(name)) {
			ctx.ui.notify(`Unknown agent: ${name}. Available: ${names.join(", ")}`, "warning");
			return;
		}

		const currentModel = ctx.model && `${ctx.model.provider}/${ctx.model.id}`;
		const baseline = defaults ?? { model: currentModel, thinking: pi.getThinkingLevel() };
		const agent = agents.get(name);
		const modelId = agent?.model ?? baseline.model;
		if (modelId && modelId !== currentModel) {
			const slash = modelId.indexOf("/");
			const model = slash === -1
				? ctx.modelRegistry.getAvailable().find((model) => model.id === modelId)
				: ctx.modelRegistry.find(modelId.slice(0, slash), modelId.slice(slash + 1));
			if (!model || !await pi.setModel(model)) {
				ctx.ui.notify(`Cannot switch to ${name}: model ${modelId} is unavailable.`, "warning");
				return;
			}
		}
		pi.setThinkingLevel(agent?.thinking ?? baseline.thinking);
		selected = name;
		defaults = name === DEFAULT ? undefined : baseline;
		pi.appendEntry(STATE, { name, defaults });
		updateTools();
		updateStatus(ctx);
	};
	const selectAgent = async (input: string, ctx: ExtensionContext) => {
		if (switching || !ctx.isIdle()) {
			ctx.ui.notify("Wait for the current action before switching agents.", "warning");
			return;
		}
		switching = true;
		try {
			await switchAgent(input, ctx);
		} finally {
			switching = false;
		}
	};

	pi.registerCommand("agent", {
		description: "Pick an agent for this session, or use /agent <name|default>",
		handler: (args, ctx) => selectAgent(args.trim(), ctx),
	});
	pi.registerShortcut("ctrl+shift+u", {
		description: "Pick an agent for this session",
		handler: (ctx) => selectAgent("", ctx),
	});
}
