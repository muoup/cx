import {useEffect, useState, type ReactNode} from "react";
import IconCopy from "@theme/Icon/Copy";
import IconSuccess from "@theme/Icon/Success";
import clsx from "clsx";

import {chlLines} from "../lib/chl-lines";

export function CopyButton({source}: {source: string}) {
    const [status, setStatus] = useState("Copy");

    useEffect(() => {
        if (status === "Copy") {
            return;
        }
        const timer = window.setTimeout(() => setStatus("Copy"), 1600);
        return () => window.clearTimeout(timer);
    }, [status]);

    async function copy() {
        try {
            await navigator.clipboard.writeText(source);
            setStatus("Copied");
        } catch {
            setStatus("Copy failed");
        }
    }

    return (
        <button className="chl-code-copy clean-btn" onClick={copy} type="button" title={status} aria-label={status} aria-live="polite">
            {status === "Copied" ? <IconSuccess aria-hidden /> : status === "Copy failed" ? "!" : <IconCopy aria-hidden />}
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
