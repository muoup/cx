import {useState} from "react";
import clsx from "clsx";

import ChlCode from "../ChlCode";
import styles from "./styles.module.css";

function server(fixed: boolean) {
    const cleanup = fixed ? "                move client |> std::tcp_connection::drop();\n" : "";

    return `import std::{collections::{span, string}, net::tcp, result} as std;

void serve(std::tcp_server& server) {
    while (true) {
        std::tcp_connection client = server
            |> std::tcp_server::accept()
            |> std::result::unwrap_or(|^auto err| => emit .{ continue; })!;

        std::span(const u8) reply = std::str::as_const_bytes("hello\\n");
        client |> std::tcp_connection::send(reply)
            |> std::result::unwrap_or(|^auto err| => emit .{
${cleanup}                continue;
            })!;

        move client |> std::tcp_connection::drop();
    }
}`;
}

export default function ServerExample() {
    const [fixed, setFixed] = useState(false);
    const source = server(fixed);
    const focus = fixed ? "move client |> std::tcp_connection::drop();" : "continue;";
    const line = source.split("\n").findIndex((text) => text.trim() === focus) + 1;
    const toggle = (
        <div className={styles.toggle} role="group" aria-label="Example version">
            <button aria-pressed={!fixed} onClick={() => setFixed(false)} type="button">Leaks</button>
            <button aria-pressed={fixed} onClick={() => setFixed(true)} type="button">Fixed</button>
        </div>
    );

    return (
        <div className={styles.example}>
            <ChlCode
                title="server.chl"
                source={source}
                tools={toggle}
                highlight={{line, kind: fixed ? "fix" : "error"}}
            />
            <div className={clsx(styles.diagnostic, fixed && styles.ok)} role="status" aria-atomic="true">
                <div key={fixed ? "ok" : "err"} className={styles.diagnosticBody}>
                    <strong>{fixed ? "Compiled" : "error[A0003]"}</strong>
                    <span>server.chl:{line}</span>
                    <p>{fixed
                        ? <>Both paths consume <code>client</code> before the next iteration.</>
                        : <><code>continue</code> leaves the loop body without consuming <code>client</code>, an <code>@nodrop</code> value.</>}
                    </p>
                </div>
            </div>
        </div>
    );
}
