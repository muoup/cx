import {createContext} from "react";
import type {useDoc} from "@docusaurus/plugin-content-docs/client";

export type Outline = Pick<ReturnType<typeof useDoc>, "metadata" | "toc" | "frontMatter">;

export const DocOutline = createContext<Outline | null>(null);
export const SetDocOutline = createContext<(outline: Outline | null) => void>(() => {});
export const DocTransition = createContext<boolean>(false);
