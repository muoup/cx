import type {ReactNode} from "react";
import OriginalCodeBlock from "@theme-original/CodeBlock";

import ChlCode from "../../components/ChlCode";

type CodeBlockProps = {
    children?: ReactNode;
    className?: string;
    language?: string;
    metastring?: string;
    title?: string;
};

function isChlCodeBlock({className, language}: CodeBlockProps) {
    return language === "chl" || className?.split(/\s+/).includes("language-chl");
}

function codeTitle({metastring, title}: CodeBlockProps) {
    if (title) {
        return title;
    }

    return metastring?.match(/title=(['"])(.*?)\1/)?.[2] ?? "";
}

export default function CodeBlock(props: CodeBlockProps): ReactNode {
    if (!isChlCodeBlock(props)) {
        return <OriginalCodeBlock {...props} />;
    }

    const source = String(props.children ?? "").replace(/\n$/, "");
    return <ChlCode source={source} title={codeTitle(props)} />;
}
