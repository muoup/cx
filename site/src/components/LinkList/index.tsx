import type {ReactNode} from "react";
import Link from "@docusaurus/Link";
import clsx from "clsx";

import styles from "./styles.module.css";

export type LinkItem = {
    to: string;
    title: string;
    description?: string;
    index?: string;
    prefix?: string;
    meta?: string;
};

type Props = {
    items: LinkItem[];
    ordered?: boolean;
    mono?: boolean;
};

export default function LinkList({items, ordered = false, mono = false}: Props): ReactNode {
    const List = ordered ? "ol" : "ul";
    const indexed = items.some((item) => item.index !== undefined);

    return (
        <List className={styles.list}>
            {items.map(({to, title, description, index, prefix, meta}) => (
                <li key={to + title}>
                    <Link className={clsx(styles.item, indexed && styles.indexed)} to={to}>
                        {indexed && <span className={styles.index}>{index ?? ""}</span>}
                        <span className={styles.body}>
                            <span className={clsx(styles.title, mono && styles.mono)}>
                                {prefix && <span className={styles.prefix}>{prefix}</span>}
                                {title}
                            </span>
                            {description && <span className={styles.description}>{description}</span>}
                        </span>
                        <span className={styles.trailing}>
                            {meta && <span className={styles.meta}>{meta}</span>}
                            <span className={styles.arrow} aria-hidden="true">→</span>
                        </span>
                    </Link>
                </li>
            ))}
        </List>
    );
}
