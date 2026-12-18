import {useRef, useState, type ReactNode} from "react";
import {useLocation} from "@docusaurus/router";
import DocsRoot from "@theme/DocsRoot";
import type {Props} from "@theme/DocsRoot";

import {DocOutline, DocTransition, SetDocOutline, type Outline} from "../lib/doc-outline";

export default function DocsRootWrapper(props: Props): ReactNode {
    const [outline, setOutline] = useState<Outline | null>(null);
    const {pathname} = useLocation();
    const initialPath = useRef(pathname);
    const navigated = useRef(false);
    if (pathname !== initialPath.current) {
        navigated.current = true;
    }

    return (
        <SetDocOutline.Provider value={setOutline}>
            <DocTransition.Provider value={navigated.current}>
                <DocOutline.Provider value={outline}>
                    <DocsRoot {...props} />
                </DocOutline.Provider>
            </DocTransition.Provider>
        </SetDocOutline.Provider>
    );
}
