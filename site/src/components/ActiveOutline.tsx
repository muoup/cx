import {useContext, type ReactNode} from "react";
import TOCItems from "@theme/TOCItems";

import {samePath} from "../lib/chapters";
import {DocOutline} from "../lib/doc-outline";

type Props = {
    docId?: string;
    href?: string;
    onNavigate?: () => void;
};

export default function ActiveOutline({docId, href, onNavigate}: Props): ReactNode {
    const doc = useContext(DocOutline);
    if (!doc || doc.frontMatter.hide_table_of_contents || doc.toc.length === 0) {
        return null;
    }

    const matches = (docId !== undefined && doc.metadata.id === docId) || samePath(doc.metadata.permalink, href);
    if (!matches) {
        return null;
    }

    return (
        <div
            className="chl-sidebar-outline"
            onClick={(event) => {
                if ((event.target as Element).closest("a")) {
                    onNavigate?.();
                }
            }}
        >
            <TOCItems
                toc={doc.toc}
                minHeadingLevel={doc.frontMatter.toc_min_heading_level}
                maxHeadingLevel={doc.frontMatter.toc_max_heading_level}
                linkClassName="table-of-contents__link"
                linkActiveClassName="table-of-contents__link--active"
            />
        </div>
    );
}
