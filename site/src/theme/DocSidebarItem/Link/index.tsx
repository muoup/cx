import {useEffect, useRef, type ReactNode} from "react";
import Link from "@docusaurus/Link";
import {isActiveSidebarItem} from "@docusaurus/plugin-content-docs/client";
import SidebarLink from "@theme-original/DocSidebarItem/Link";
import type {Props} from "@theme/DocSidebarItem/Link";

import ActiveOutline from "../../../components/ActiveOutline";
import {chapterLabel} from "../../../lib/chapters";

function ActivePage({item, onItemClick, number}: Props & {number?: string}): ReactNode {
    const page = useRef<HTMLLIElement>(null);

    useEffect(() => {
        page.current?.scrollIntoView({block: "nearest"});
    }, [item.href]);

    return (
        <li ref={page} className="menu__list-item chl-active-page">
            <Link
                className="menu__link menu__link--active"
                aria-current="page"
                to={item.href}
                data-chapter={number}
                onClick={() => onItemClick?.(item)}
            >
                {item.label}
            </Link>
            <ActiveOutline docId={item.docId} href={item.href} onNavigate={() => onItemClick?.(item)} />
        </li>
    );
}

export default function LinkWrapper(props: Props): ReactNode {
    const chapter = chapterLabel(props.item.label);
    const item = chapter ? {...props.item, label: chapter.title} : props.item;
    const number = chapter?.number.toString().padStart(2, "0");

    if (isActiveSidebarItem(item, props.activePath)) {
        return <ActivePage {...props} item={item} number={number} />;
    }

    return <SidebarLink {...props} item={item} data-chapter={number} />;
}
