import {useEffect, useRef, useState, type ComponentProps, type ReactNode} from "react";
import clsx from "clsx";
import Link from "@docusaurus/Link";
import {isActiveSidebarItem, useVisibleSidebarItems} from "@docusaurus/plugin-content-docs/client";
import DocSidebarItems from "@theme/DocSidebarItems";
import DocSidebarItemLink from "@theme/DocSidebarItem/Link";
import type {Props} from "@theme/DocSidebarItem/Category";
import type {PropSidebarItemLink} from "@docusaurus/plugin-content-docs";

import ActiveOutline from "../../../components/ActiveOutline";
import {samePath} from "../../../lib/chapters";

export default function DocSidebarItemCategory({item, onItemClick, activePath, level, index, ...props}: Props): ReactNode {
    const visibleChildren = useVisibleSidebarItems(item.items, activePath);
    const isActive = isActiveSidebarItem(item, activePath);
    const isCurrentPage = samePath(item.href, activePath);
    const entry = useRef<HTMLLIElement>(null);
    const [collapsed, setCollapsed] = useState(() => (item.collapsible ? (isActive ? false : item.collapsed) : false));

    useEffect(() => {
        if (item.collapsible && isActive) {
            setCollapsed(false);
        }
    }, [item.collapsible, isActive, activePath]);

    useEffect(() => {
        if (isCurrentPage) {
            entry.current?.scrollIntoView({block: "nearest"});
        }
    }, [isCurrentPage, activePath]);

    if (visibleChildren.length === 0) {
        if (!item.href) {
            return null;
        }
        const {type, collapsed: _c, collapsible: _cl, items: _i, linkUnlisted: _u, ...rest} = item;
        const linkItem: PropSidebarItemLink = {type: "link", ...rest, href: item.href};
        return <DocSidebarItemLink item={linkItem} onItemClick={onItemClick} activePath={activePath} level={level} index={index} {...props} />;
    }

    const handleClick: ComponentProps<"a">["onClick"] = (event) => {
        onItemClick?.(item);
        if (item.collapsible) {
            if (item.href && !isCurrentPage) {
                setCollapsed(false);
            } else {
                event.preventDefault();
                setCollapsed((prev) => !prev);
            }
        }
    };

    return (
        <li
            ref={entry}
            className={clsx(
                "theme-doc-sidebar-item-category",
                `theme-doc-sidebar-item-category-level-${level}`,
                "menu__list-item",
                collapsed && "menu__list-item--collapsed",
                isCurrentPage && "chl-active-category",
                item.className,
            )}
        >
            <div className={clsx("menu__list-item-collapsible", isCurrentPage && "menu__list-item-collapsible--active")}>
                <Link
                    className={clsx("menu__link", {
                        "menu__link--sublist": item.collapsible,
                        "menu__link--sublist-caret": !item.href && item.collapsible,
                        "menu__link--active": isActive,
                    })}
                    onClick={handleClick}
                    aria-current={isCurrentPage ? "page" : undefined}
                    href={item.href ?? (item.collapsible ? "#" : undefined)}
                    {...props}
                >
                    <span>{item.label}</span>
                </Link>
                {item.href && item.collapsible && (
                    <button
                        aria-label={collapsed ? `Expand ${item.label}` : `Collapse ${item.label}`}
                        aria-expanded={!collapsed}
                        type="button"
                        className="clean-btn menu__caret"
                        onClick={(event) => {
                            event.preventDefault();
                            setCollapsed((prev) => !prev);
                        }}
                    />
                )}
            </div>
            {isCurrentPage && <ActiveOutline href={item.href} onNavigate={() => onItemClick?.(item)} />}
            <div className={clsx("chl-collapse", collapsed && "chl-collapse--closed")}>
                <ul className="menu__list" aria-hidden={collapsed || undefined}>
                    <DocSidebarItems
                        items={item.items}
                        tabIndex={collapsed ? -1 : 0}
                        onItemClick={onItemClick}
                        activePath={activePath}
                        level={level + 1}
                    />
                </ul>
            </div>
        </li>
    );
}
