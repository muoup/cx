import {useContext, useEffect, type ReactNode} from "react";
import clsx from "clsx";
import type {Props} from "@theme/DocItem/Layout";
import DocBreadcrumbs from "@theme/DocBreadcrumbs";
import DocItemContent from "@theme/DocItem/Content";
import DocItemFooter from "@theme/DocItem/Footer";
import DocItemPaginator from "@theme/DocItem/Paginator";
import DocVersionBanner from "@theme/DocVersionBanner";
import DocVersionBadge from "@theme/DocVersionBadge";
import ContentVisibility from "@theme/ContentVisibility";
import {useDoc, useDocsSidebar} from "@docusaurus/plugin-content-docs/client";

import {chapterLabel, sidebarLinks} from "../../../lib/chapters";
import {DocDescriptionContext} from "../../../lib/doc-description";
import {DocTransition, SetDocOutline} from "../../../lib/doc-outline";

export default function DocItemLayout({children}: Props): ReactNode {
    const doc = useDoc();
    const sidebar = useDocsSidebar();
    const item = sidebarLinks(sidebar?.items ?? []).find((entry) => entry.docId === doc.metadata.id);
    const chapter = item && chapterLabel(item.label)?.number;
    const setOutline = useContext(SetDocOutline);
    const animate = useContext(DocTransition);

    useEffect(() => {
        setOutline(doc);
        return () => setOutline(null);
    }, [doc, setOutline]);

    return (
        <div
            key={doc.metadata.id}
            className={clsx(chapter && "chl-chapter", animate && "chl-doc-enter")}
            style={chapter ? {counterReset: `chl-chapter ${chapter} chl-sec`} : undefined}
        >
            <ContentVisibility metadata={doc.metadata} />
            <DocVersionBanner />
            <article>
                <DocBreadcrumbs />
                <DocVersionBadge />
                <DocDescriptionContext.Provider value={doc.frontMatter.description}>
                    <DocItemContent>{children}</DocItemContent>
                </DocDescriptionContext.Provider>
                <DocItemFooter />
            </article>
            {(doc.metadata.previous || doc.metadata.next) && <DocItemPaginator />}
        </div>
    );
}
