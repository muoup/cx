import type {ReactNode} from "react";
import {useDocsSidebar, useDocsVersion} from "@docusaurus/plugin-content-docs/client";

import {chapterLabel, sidebarLinks} from "../../lib/chapters";
import LinkList from "../LinkList";

export default function ChapterList(): ReactNode {
    const sidebar = useDocsSidebar();
    const {docs} = useDocsVersion();

    const items = sidebarLinks(sidebar?.items ?? []).flatMap((item) => {
        const chapter = chapterLabel(item.label);
        if (!chapter) {
            return [];
        }
        return [{
            to: item.href,
            title: chapter.title,
            index: String(chapter.number).padStart(2, "0"),
            description: item.docId ? docs[item.docId]?.description : undefined,
        }];
    });

    return <LinkList items={items} ordered />;
}
