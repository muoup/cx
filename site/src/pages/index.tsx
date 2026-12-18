import type {ReactNode} from "react";
import clsx from "clsx";
import Link from "@docusaurus/Link";
import Layout from "@theme/Layout";
import Heading from "@theme/Heading";

import Foliage from "../components/Foliage";
import CodeBlock from "@theme/CodeBlock";
import {CopyButton} from "../components/ChlCode";
import ServerExample from "../components/ServerExample";
import {useBreezeReveal} from "../lib/breeze";
import styles from "./index.module.css";

type Principle = {
    title: string;
    body: ReactNode;
    files: {name: string; code: string}[];
    link?: {to: string; label: string};
};

const principles: Principle[] = [
    {
        title: "Linear resources",
        body: (
            <>
                <p>
                    Chloro gives the tools to write safe code with no hidden behavior, no destructors, no garbage collector, everything is manually handled but rules are well-enforced.
                </p>
                <p>
                    Use <code>@nodrop</code> to define a resource that must be cleaned up before they are dropped, requiring an explicit leak. All cleanup is done through standard explicit methods, and the compiler enforced that resources are never leaked unexpectedly.
                </p>
            </>
        ),
        files: [
            {
                name: "string.chl",
                code: `#include <stdlib.h>

struct string : @nodrop {
    char* data;
    usize length;
    usize capacity;
};

void string::drop(string this) {
    free(this.data);
    @leak(this);
}

usize take_length(string s) {
    defer move s |> string::drop();
    return s.length;
}`,
            },
        ],
        link: {to: "/docs/spec/ownership", label: "Ownership and cleanup"},
    },
    {
        title: "Modern features",
        body: (
            <>
                <p>
                    Chloro takes a modest set of modern language syntax including modules, tagged unions, and pattern matching to enable safe and expressive programming with a smaller language core in favor of an extensive comptime for type-safe meta code generation.
                </p>
                <p>
                    Features like member functions, operator overloading, and template specialization are intentionally excluded, every symbol corresponds to a single well-defined meaning, and hidden behavior is avoided in favor of explicit and readable idioms.
                </p>
            </>
        ),
        files: [
            {
                name: "shape.chl",
                code: `enum union shape {
    circle :: f64,
    rectangle :: struct { f64 width; f64 height; },
    point
};

f64 get_area(shape& s) => match (s) {
    circle(auto r) => r * r * 3.14159,
    rectangle(auto r) => r.width * r.height,
    point() => 0.0,
};`,
            },
        ],
        link: {to: "/docs/spec/patterns", label: "Patterns and tagged unions"},
    },
    {
        title: "C Compatibility",
        body: (
            <>
                <p>
                    The Chloro compiler is an in-progress drop-in replacement for compilers like gcc and clang, and due to the backward compatibility of the language, any Chloro file can directly include a C header and call C functions without any wrappers or bindings.
                </p>
                <p>
                    The build system of the compiler is also designed with first-class support for C interoperability. Ordinary <code>.chl</code> modules can expose public extern C definitions through generated C headers, while remaining available through normal module imports. Library targets select their header modules in <code>chl.lua</code>.
                </p>
            </>
        ),
        files: [
            {
                name: "mathlib.chl",
                code: `public extern "C":

i32 add(i32 a, i32 b) {
    return a + b;
}`,
            },
            {
                name: "chl.lua",
                code: `package("mathlib")
stdlib("std")

local lib = target("mathlib", "ffi-lib")
lib:headers("mathlib.chl")`,
            },
            {
                name: "main.c",
                code: `#include <stdio.h>
#include "mathlib.h"

int main(void) {
    printf("3 + 4 = %d\\n", add(3, 4));
}`,
            },
        ],
        link: {to: "/docs/getting-started/c-interop", label: "Libraries and C Interop"},
    },
];

const standing: {title: string; items: ReactNode[]}[] = [
    {
        title: "Works today",
        items: [
            "Cranelift code generation, the default backend",
            <><code>chloro init</code>, <code>chloro build</code>, and <code>chl.lua</code> projects</>,
            "Linear resources, tagged unions, and comptime functions",
            "Most C99 code, compiled unchanged",
        ],
    },
    {
        title: "Not there yet",
        items: [
            "Full C99 coverage",
            "Complete verification of safe functions and contracts",
            "Lifetime tracking",
            "Stability guarantees between releases",
        ],
    },
];

const installCommands = ["git clone https://github.com/muoup/chloro.git", "cd chloro && cargo build --release"];

function Install() {
    return (
        <div className={styles.install}>
            <div className={styles.installHead}>
                <span>Build from source</span>
                <CopyButton source={installCommands.join("\n")} />
            </div>
            <pre>
                {installCommands.map((command) => (
                    <span key={command}>
                        <span className={styles.prompt}>$ </span>
                        {command}
                        {"\n"}
                    </span>
                ))}
            </pre>
        </div>
    );
}

function Hero() {
    return (
        <section className={styles.hero}>
            <div className={styles.heroGrid}>
                <div className={styles.heroCopy}>
                    <Heading as="h1" className={styles.title}>
                        Low-level control for safe, traceable, and performant systems.
                    </Heading>
                    <p className={styles.lede}>
                        Chloro is an experimental systems language taking an alternative approach to modernizing C. All code is explicit, every reference is easily traced to its definition, and the compiler provides safety measures you can gradually adopt to ensure your codebase does what you expect.
                    </p>
                    <Install />
                    <div className={styles.actions}>
                        <Link className={styles.button} to="/docs/getting-started">
                            Getting started
                        </Link>
                        <Link to="/docs/spec/overview">Language spec</Link>
                        <Link to="https://github.com/muoup/chloro">GitHub</Link>
                    </div>
                </div>
                <div className={styles.heroDemo}>
                    <ServerExample />
                </div>
            </div>
            <a className={styles.scrollHint} href="#principles">
                Principles
                <span className={styles.scrollPipe} aria-hidden="true">
                    |&gt;
                </span>
            </a>
        </section>
    );
}

function Eyebrow({children}: {children: ReactNode}) {
    return (
        <Heading as="h2" className={styles.eyebrow}>
            <span className={styles.pipe}>|&gt;</span>
            {children}
        </Heading>
    );
}

function Principles() {
    return (
        <section className={styles.section} id="principles">
            <Eyebrow>Principles</Eyebrow>
            {principles.map(({title, body, files, link}) => (
                <article className={styles.principle} key={title} data-breeze="">
                    <div className={styles.principleText}>
                        <h3>{title}</h3>
                        {body}
                        {link && (
                            <Link className={styles.more} to={link.to}>
                                {link.label} <span className={styles.moreArrow} aria-hidden="true">→</span>
                            </Link>
                        )}
                    </div>
                    <div className={styles.principleCode}>
                        {files.map(({name, code}) => (
                            <CodeBlock key={name} language={name.split(".").pop()} title={name}>
                                {code}
                            </CodeBlock>
                        ))}
                    </div>
                </article>
            ))}
        </section>
    );
}

function Standing() {
    return (
        <section className={clsx(styles.section, styles.standingSection)} id="status" data-breeze="">
            <div className={styles.standingIntro}>
                <Eyebrow>Where it stands</Eyebrow>
                <p>
                    Chloro is a research preview. The compiler builds working programs, but the language and
                    standard library are still changing.
                </p>
                <Link className={styles.more} to="/docs/getting-started/status">
                    Project status <span className={styles.moreArrow} aria-hidden="true">→</span>
                </Link>
            </div>
            <div className={styles.standing}>
                {standing.map(({title, items}) => (
                    <div key={title}>
                        <h3>{title}</h3>
                        <ul>
                            {items.map((item, index) => (
                                <li key={index}>{item}</li>
                            ))}
                        </ul>
                    </div>
                ))}
            </div>
        </section>
    );
}

export default function Home(): ReactNode {
    const pageRef = useBreezeReveal();

    return (
        <Layout
            title="The Chloro Programming Language"
            description="An experimental systems language built as a superset of C, with linear resources and no hidden control flow."
            wrapperClassName="landing-page"
        >
            <Foliage full />
            <main className={styles.page} ref={pageRef}>
                <Hero />
                <Principles />
                <Standing />
            </main>
        </Layout>
    );
}
