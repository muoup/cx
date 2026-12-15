import {useEffect, useRef} from "react";

export function useBreezeReveal() {
    const rootRef = useRef<HTMLElement>(null);

    useEffect(() => {
        const root = rootRef.current;
        if (!root || window.matchMedia("(prefers-reduced-motion: reduce)").matches || !("IntersectionObserver" in window)) {
            return;
        }

        const targets = Array.from(root.querySelectorAll<HTMLElement>("[data-breeze]"));
        const pending = targets.filter((el) => el.getBoundingClientRect().top > window.innerHeight * 0.92);
        if (pending.length === 0) {
            return;
        }

        pending.forEach((el) => el.setAttribute("data-breeze", "hidden"));

        const observer = new IntersectionObserver(
            (entries) => {
                for (const entry of entries) {
                    if (entry.isIntersecting) {
                        entry.target.setAttribute("data-breeze", "shown");
                        observer.unobserve(entry.target);
                    }
                }
            },
            {threshold: 0.12, rootMargin: "0px 0px -36px 0px"},
        );

        pending.forEach((el) => observer.observe(el));
        return () => observer.disconnect();
    }, []);

    return rootRef;
}
