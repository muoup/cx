import {useState, type ReactNode} from "react";
import clsx from "clsx";

import {chlLines} from "../lib/chl-lines";

export function CopyButton({source}: {source: string}) {
    const [status, setStatus] = useState("Copy");

    async function copy() {
        try {
            await navigator.clipboard.writeText(source);
            setStatus("Copied");
        } catch {
            setStatus("Copy failed");
        }
        window.setTimeout(() => setStatus("Copy"), 1600);
    }

    return (
        <button className="chl-code-copy clean-btn" onClick={copy} type="button" aria-live="polite">
            {status}
        </button>
    );
}

type Props = {
    source: string;
    title?: string;
    tools?: ReactNode;
    highlight?: {line: number; kind: "error" | "fix"};
};

export default function ChlCode({source, title, tools, highlight}: Props) {
    const lines = chlLines(source);

    return (
        <div className="theme-code-block chl-code-block-container">
            {title && (
                <div className="chl-code-block-title">
                    <span>{title}</span>
                    {tools}
                    <CopyButton source={source} />
                </div>
            )}
            <div className="chl-code-block-content">
                <pre className={clsx("chl-code-block", lines.length === 1 && "chl-code-block--single")} tabIndex={0}>
                    <code className="chl-code-lines">
                        {lines.map((line, index) => (
                            <span
                                className={clsx("chl-line", highlight?.line === index + 1 && `chl-line-${highlight.kind}`)}
                                data-n={index + 1}
                                key={index}
                            >
                                {line}
                                {"\n"}
                            </span>
                        ))}
                    </code>
                </pre>
                {!title && <CopyButton source={source} />}
            </div>
        </div>
    );
}
