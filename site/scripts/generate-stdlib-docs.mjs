import {execFileSync} from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import {fileURLToPath} from "node:url";

import {tokenizeChl} from "../src/lib/chl-syntax.mjs";

const siteDirectory = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "..");
const repositoryDirectory = path.resolve(siteDirectory, "..");
const libraryDirectory = path.join(repositoryDirectory, "lib", "std");
const outputDirectory = path.join(siteDirectory, "docs", "stdlib");
const sourceBase = "https://github.com/muoup/cx/blob/main/lib/std";
const excludedPrefixes = ["std::intrinsic"];

function readDocumentation() {
    const options = {cwd: repositoryDirectory, encoding: "utf8", maxBuffer: 64 * 1024 * 1024, stdio: ["ignore", "pipe", "inherit"]};
    const output = process.env.CHL_BIN
        ? execFileSync(process.env.CHL_BIN, ["doc", libraryDirectory], options)
        : execFileSync("cargo", ["run", "--quiet", "--release", "-p", "chloro", "--", "doc", libraryDirectory], options);
    return JSON.parse(output);
}

function isExcluded(moduleName) {
    return excludedPrefixes.some((prefix) => moduleName === prefix || moduleName.startsWith(`${prefix}::`));
}

function moduleSlug(moduleName) {
    return moduleName.replaceAll("::", "/");
}

function sourceLink(module, line) {
    const label = inlineCode(`lib/std/${module.source}`);
    return `[${label}](${sourceBase}/${module.source}${line ? `#L${line}` : ""})`;
}

function yamlString(value) {
    return JSON.stringify(String(value ?? ""));
}

function inlineCode(value) {
    return `\`${String(value ?? "").replaceAll("`", "\\`")}\``;
}

function htmlText(value) {
    return String(value ?? "")
        .replaceAll("&", "&amp;")
        .replaceAll("<", "&lt;")
        .replaceAll(">", "&gt;")
        .replaceAll('"', "&quot;")
        .replaceAll("'", "&#39;");
}

function mdxText(value) {
    return htmlText(value).replace(/[{}*_`[\]\\]/g, (character) => `&#${character.charCodeAt(0)};`);
}

function mdxMarkdown(markdown) {
    return markdown
        .split(/(^(?:```|~~~)[^\n]*\n[\s\S]*?^(?:```|~~~)[ \t]*$)/m)
        .map((part, index) =>
            index % 2 === 1
                ? part
                : part
                    .split(/(`[^`\n]*`)/)
                    .map((text, inner) => (inner % 2 === 1 ? text : text.replace(/[{}]/g, "\\$&").replaceAll("<", "&lt;")))
                    .join(""),
        )
        .join("");
}

function tokens(code, start, end) {
    let offset = 0;
    return tokenizeChl(code)
        .map(({text, kind}) => {
            const part = text.slice(Math.max(start - offset, 0), Math.max(end - offset, 0));
            offset += text.length;
            return part && kind ? `<span className="chl-token-${kind}">${mdxText(part)}</span>` : mdxText(part);
        })
        .join("");
}

function reference(qualified, {file, id}, fromFile) {
    const parts = qualified.split("::");
    const name = parts.pop();
    let href;
    if (file === fromFile) {
        href = `#${id}`;
    } else {
        const target = `${path.posix.relative(path.posix.dirname(fromFile), file)}.md#${id}`;
        href = target.startsWith(".") ? target : `./${target}`;
    }
    return `[<span className="chl-stdlib-ref">${parts.map(mdxText).join("::")}::<span className="chl-token-type">${mdxText(name)}</span></span>](${href})`;
}

function highlighted(code, start, end, fromFile) {
    const pieces = [];
    let cursor = start;
    for (const match of code.slice(start, end).matchAll(/\bstd(?:::\w+)+/g)) {
        const target = typeIndex.get(match[0]);
        if (target) {
            const at = start + match.index;
            pieces.push(tokens(code, cursor, at), reference(match[0], target, fromFile));
            cursor = at + match[0].length;
        }
    }
    return pieces.join("") + tokens(code, cursor, end);
}

function span(className, content) {
    return `<span className="${className}">${content}</span>`;
}

function qualifiedName(name) {
    return name.split(/(?<=::)/).map((part) => `<span className="chl-stdlib-segment">${mdxText(part)}</span>`).join("");
}

function itemId(item) {
    return item.name.replaceAll("::", "-").toLowerCase();
}

const signatureWidth = 64;

function parameterRanges(signature, open, close) {
    const ranges = [];
    let depth = 0;
    let start = open + 1;
    for (let index = start; index <= close; index++) {
        const character = signature[index];
        if ("(<".includes(character)) {
            depth++;
        } else if (")>".includes(character) && index < close) {
            depth--;
        } else if ((character === "," && depth === 0) || index === close) {
            const text = signature.slice(start, index);
            const leading = text.length - text.trimStart().length;
            if (text.trim()) {
                ranges.push([start + leading, index]);
            }
            start = index + 1;
        }
    }
    return ranges;
}

function renderSignature(signature, name, fromFile) {
    const at = signature.indexOf(name);
    if (at < 0) {
        return span("chl-stdlib-name", qualifiedName(name));
    }

    const end = at + name.length;
    const open = signature.indexOf("(", end);
    const close = signature.lastIndexOf(")");
    const parameters = open < 0 || close < open || signature.length <= signatureWidth ? [] : parameterRanges(signature, open, close);
    const rest = parameters.length === 0
        ? highlighted(signature, end, signature.length, fromFile)
        : [
            highlighted(signature, end, open + 1, fromFile),
            ...parameters.map(([start, stop], index) =>
                span("chl-stdlib-parameter", highlighted(signature, start, stop, fromFile) + (index < parameters.length - 1 ? "," : "")),
            ),
            highlighted(signature, close, signature.length, fromFile),
        ].join("");

    return [
        span("chl-stdlib-signature", highlighted(signature, 0, at, fromFile)),
        span("chl-stdlib-name", qualifiedName(name)),
        span("chl-stdlib-signature", rest),
    ].join("");
}

function renderDoc(doc) {
    if (!doc) {
        return [];
    }
    const blocks = [doc.summary, doc.body].filter(Boolean).map(mdxMarkdown);
    if (doc.parameters.length > 0) {
        const rows = doc.parameters.map(({name, description}) => `| ${inlineCode(name)} | ${mdxMarkdown(description).replaceAll("|", "\\|")} |`);
        blocks.push(["#### Parameters", "", "| Name | Description |", "| --- | --- |", ...rows].join("\n"));
    }
    if (doc.returns) {
        blocks.push(`#### Returns\n\n${mdxMarkdown(doc.returns)}`);
    }
    if (doc.examples) {
        blocks.push(`#### Examples\n\n${mdxMarkdown(doc.examples)}`);
    }
    return blocks;
}

function renderItem(item, fromFile) {
    const heading = item.kind === "type"
        ? `### <code>${span("chl-stdlib-name", qualifiedName(item.name))}</code> \\{#${itemId(item)}}`
        : `### <code>${renderSignature(item.declaration, item.name, fromFile)}</code> \\{#${itemId(item)}}`;
    const declaration = item.kind === "type" ? [["~~~chl", item.declaration, "~~~"].join("\n")] : [];
    const blocks = [...declaration, ...renderDoc(item.doc)];
    if (!blocks.length) {
        return heading;
    }
    return [heading, "", `<div className="chl-stdlib-item">`, "", ...blocks.flatMap((block) => [block, ""]), "</div>"].join("\n");
}

const sections = [
    ["type", "Types"],
    ["function", "Functions"],
    ["global", "Globals"],
];

function plural(count, noun) {
    return `${count} ${noun}${count === 1 ? "" : "s"}`;
}

function itemSummary(module) {
    if (!module || module.items.length === 0) {
        return "";
    }
    const counts = sections
        .map(([kind]) => [kind, module.items.filter((item) => item.kind === kind).length])
        .filter(([, count]) => count > 0);
    if (counts.length === 1) {
        return plural(counts[0][1], counts[0][0]);
    }
    return counts.map(([kind, count]) => plural(count, kind)).join(" · ");
}

function nodeMeta(node) {
    const parts = [];
    if (node.children.length > 0) {
        parts.push(plural(node.children.length, "submodule"));
    }
    if (node.module) {
        if (node.children.length > 0 && node.module.items.length > 0) {
            parts.push(plural(node.module.items.length, "item"));
        } else if (node.children.length === 0) {
            const summary = itemSummary(node.module);
            if (summary) {
                parts.push(summary);
            }
        }
    }
    return parts.join(" · ");
}

function exportPreview(module, nodeName) {
    if (!module || module.items.length === 0) {
        return "No public items yet.";
    }
    const types = module.items.filter((item) => item.kind === "type" && !item.name.includes("::")).map((item) => item.name);
    const preferred = types.length > 0 ? types : module.items.map((item) => item.name);
    const unique = [...new Set(preferred)];
    if (unique.length === 1 && unique[0] === nodeName) {
        return undefined;
    }
    const shown = unique.slice(0, 4).join(", ");
    return unique.length > 4 ? `${shown}, …` : shown;
}

function nodeSummary(node) {
    if (node.module?.doc?.summary) {
        return node.module.doc.summary;
    }
    if (node.children.length > 0) {
        return node.children.map((child) => child.name).join(", ");
    }
    return exportPreview(node.module, node.name);
}

function buildTree(modules) {
    const root = {name: "std", fullName: "std", slug: "std", depth: 0, module: null, childMap: new Map(), children: []};

    for (const module of modules) {
        const parts = moduleSlug(module.module).split("/");
        let cursor = root;
        for (let i = 1; i < parts.length; i++) {
            const segment = parts[i];
            let next = cursor.childMap.get(segment);
            if (!next) {
                const slug = parts.slice(0, i + 1).join("/");
                next = {
                    name: segment,
                    fullName: parts.slice(0, i + 1).join("::"),
                    slug,
                    depth: i,
                    module: null,
                    childMap: new Map(),
                    children: [],
                };
                cursor.childMap.set(segment, next);
            }
            cursor = next;
        }
        cursor.module = module;
    }

    function finalize(node) {
        node.children = [...node.childMap.values()].sort((a, b) => a.name.localeCompare(b.name));
        node.file = node.children.length > 0 ? `${node.slug}/index` : node.slug;
        node.children.forEach(finalize);
    }
    finalize(root);
    return root;
}

function linkListItems(nodes, prefix) {
    return nodes.map((child) => {
        const description = nodeSummary(child);
        const meta = nodeMeta(child);
        return {
            to: `/docs/stdlib/${child.slug}`,
            prefix,
            title: child.name,
            ...(description ? {description} : {}),
            ...(meta ? {meta} : {}),
        };
    });
}

function renderLinkList(nodes, prefix) {
    return `<LinkList mono items={${JSON.stringify(linkListItems(nodes, prefix), null, 2)}} />`;
}

function renderNode(node, position) {
    const isDir = node.children.length > 0;
    const module = node.module;
    const body = module
        ? sections.flatMap(([kind, title]) => {
            const items = module.items.filter((item) => item.kind === kind);
            return items.length > 0 ? [`## ${title}\n\n${items.map((item) => renderItem(item, node.file)).join("\n\n")}`] : [];
        })
        : [];

    const hasSections = body.length > 0 || (isDir && Boolean(module));
    const description = node.depth === 0
        ? "Top-level modules of the Chloro standard library."
        : module?.doc?.summary;
    const frontmatter = [
        "---",
        `title: ${yamlString(node.fullName)}`,
        !isDir ? `sidebar_label: ${yamlString(node.name)}` : null,
        !isDir ? `sidebar_position: ${position}` : null,
        "pagination_prev: null",
        "pagination_next: null",
        hasSections ? "toc_max_heading_level: 2" : "hide_table_of_contents: true",
        description ? `description: ${yamlString(description)}` : null,
        "---",
    ].filter(Boolean);

    const blocks = [];
    if (isDir) {
        blocks.push(`import LinkList from "@site/src/components/LinkList";`, "");
    }
    blocks.push(`<div className="chl-stdlib-page">`, "", `# ${node.fullName}`, "");

    if (module) {
        blocks.push(`<div className="chl-stdlib-meta">`, "", `Source: ${sourceLink(module)}`, "", "</div>", "");
        blocks.push(...renderDoc(module.doc).flatMap((block) => [block, ""]));
    }

    if (isDir) {
        if (module) {
            blocks.push("## Submodules", "");
        }
        blocks.push(renderLinkList(node.children, `${node.fullName}::`), "");
    }

    if (body.length > 0) {
        blocks.push(body.join("\n\n"), "");
    } else if (module && !isDir && !module.doc?.summary && !module.doc?.body) {
        blocks.push(`<p className="chl-stdlib-empty">This module currently defines no public items.</p>`, "");
    }

    blocks.push("</div>", "");
    return [...frontmatter, "", ...blocks].join("\n");
}

function renderIndex(stdRoot) {
    const stdEntry = [
        {
            to: "/docs/stdlib/std",
            title: "std",
            description: stdRoot.children.map((child) => child.name).join(", "),
            meta: plural(stdRoot.children.length, "module"),
        },
    ];

    return [
        "---",
        "title: Standard Library",
        "sidebar_position: 1",
        "pagination_prev: null",
        "pagination_next: null",
        "hide_table_of_contents: true",
        "description: Reference for the Chloro standard library, generated from lib/std.",
        "---",
        "",
        `import LinkList from "@site/src/components/LinkList";`,
        "",
        `<div className="chl-stdlib-page">`,
        "",
        "# Standard Library",
        "",
        "The Chloro standard library provides foundational types, memory allocators, collections, I/O, networking, streams, and threading primitives.",
        "",
        "Mount it in `chl.lua` with `stdlib(\"std\")` and import modules from `std::*`:",
        "",
        "```chl",
        "import std::{collections::string, io::stdio, result} as std;",
        "```",
        "",
        "This reference is generated by `chloro doc` from the public declarations and doc comments in `lib/std`.",
        "",
        `<LinkList mono items={${JSON.stringify(stdEntry, null, 2)}} />`,
        "",
        "</div>",
        "",
    ].join("\n");
}

function writeTree(node, position) {
    const outputPath = path.join(outputDirectory, `${node.file}.md`);
    fs.mkdirSync(path.dirname(outputPath), {recursive: true});
    fs.writeFileSync(outputPath, renderNode(node, position));

    if (node.children.length > 0) {
        const category = {
            label: node.name,
            position,
            collapsible: true,
            collapsed: node.depth > 0,
            link: {
                type: "doc",
                id: `stdlib/${node.file}`,
            },
        };
        fs.writeFileSync(path.join(outputDirectory, node.slug, "_category_.json"), JSON.stringify(category, null, 2) + "\n");
        node.children.forEach((child, index) => writeTree(child, index + 1));
    }
}

const raw = readDocumentation();
const modules = raw.modules.filter((module) => !isExcluded(module.module));

if (modules.length === 0) {
    throw new Error(`chloro doc found no modules in ${libraryDirectory}`);
}

const tree = buildTree(modules);

const moduleFiles = new Map();
function indexFiles(node) {
    if (node.module) {
        moduleFiles.set(node.module.module, node.file);
    }
    node.children.forEach(indexFiles);
}
indexFiles(tree);

const typeIndex = new Map(
    modules.flatMap((module) =>
        module.items
            .filter((item) => item.kind === "type")
            .map((item) => [`${module.module}::${item.name}`, {file: moduleFiles.get(module.module), id: itemId(item)}]),
    ),
);

fs.rmSync(outputDirectory, {recursive: true, force: true});
fs.mkdirSync(outputDirectory, {recursive: true});
fs.writeFileSync(path.join(outputDirectory, "index.md"), renderIndex(tree));

writeTree(tree, 1);

console.log(`Generated ${modules.length} standard-library module pages.`);
