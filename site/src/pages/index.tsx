import type {ReactNode} from "react";
import clsx from "clsx";
import Link from "@docusaurus/Link";
import Layout from "@theme/Layout";
import Heading from "@theme/Heading";

import Foliage from "../components/Foliage";
import CodeBlock from "@theme/CodeBlock";
import {CopyButton} from "../components/ChlCode";
import ServerExample from "../components/ServerExample";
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
                    Mark a resource <code>@nodrop</code> and the compiler checks that every path consumes it, including early returns and loop exits.
                </p>
                <p>
                    The caller hands ownership to <code>drop</code> with <code>move</code>. After freeing the buffer, <code>@leak</code> consumes the remaining wrapper.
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
        title: "Tagged unions",
        body: (
            <>
                <p>
                    Each variant carries its own payload. A circle stores a radius, a rectangle stores two dimensions, and a point needs no data.
                </p>
                <p>
                    A <code>match</code> must cover every variant. Adding another shape makes the compiler flag the missing case.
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
        title: "C compatibility",
        body: (
            <>
                <p>
                    Include C headers directly in a Chloro module. To call Chloro from C, export functions with <code>public extern "C"</code>.
                </p>
                <p>
                    Select the modules in <code>chl.lua</code> to generate their C headers. Other Chloro code can still import the modules directly.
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

const installCommands = ["git clone https://github.com/muoup/cx.git", "cd cx && cargo build --release"];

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
                <div>
                    <Heading as="h1" className={styles.title}>
                        Chloro
                    </Heading>
                    <p className={styles.lede}>
                        An experimental systems language that extends C with explicit resource ownership, pattern matching, and compile-time programming.
                    </p>
                    <Install />
                    <div className={styles.actions}>
                        <Link className={styles.button} to="/docs/getting-started">
                            Getting started
                        </Link>
                        <Link to="/docs/spec/overview">Language spec</Link>
                        <Link to="https://github.com/muoup/cx">GitHub</Link>
                    </div>
                </div>
                <ServerExample />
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
                <article className={styles.principle} key={title}>
                    <div className={styles.principleText}>
                        <h3>{title}</h3>
                        {body}
                        {link && (
                            <Link className={styles.more} to={link.to}>
                                {link.label} →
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
        <section className={clsx(styles.section, styles.standingSection)} id="status">
            <div className={styles.standingIntro}>
                <Eyebrow>Where it stands</Eyebrow>
                <p>
                    Chloro is a research preview. The compiler builds working programs, but the language and
                    standard library are still changing.
                </p>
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
    return (
        <Layout
            title="Chloro"
            description="An experimental systems language built as a superset of C, with linear resources and no hidden control flow."
            wrapperClassName="landing-page"
        >
            <Foliage full />
            <main className={styles.page}>
                <Hero />
                <div className={styles.sheet}>
                    <Principles />
                    <Standing />
                </div>
            </main>
        </Layout>
    );
}
