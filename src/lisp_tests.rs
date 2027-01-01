// Copyright (C) 2027 Oskar Lundström

// This file is part of tiny-lsp-client.

// tiny-lsp-client is free software: you can redistribute it and/or modify it
// under the terms of the GNU General Public License as published by the Free
// Software Foundation, either version 3 of the License, or (at your option) any
// later version.

// tiny-lsp-client is distributed in the hope that it will be useful, but
// WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
// FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public License for more
// details.

// You should have received a copy of the GNU General Public License along with
// tiny-lsp-client. If not, see <https://www.gnu.org/licenses/>.

use std::process::Command;
use std::process::Stdio;

#[test]
fn hej() {
    let test_names = vec![
        "start-server-hooks-test",
        "toggle-tlc-mode-test",
        "toggle-tlc-mode-by-changing-major-mode-test",
        "revert-buffer-test",
        "edit-test",
        "edit-with-restriction-test",
        "kill-buffer-test",
        "open-non-existing-file-test",
        "stop-server-test",
        "kill-server-process-test",
        "restart-server-test",
        "completion-at-point-end-to-end-test",
        "capf-all-completions-test",
        "capf-test-completion-test",
        "capf-try-completion-test",
        "capf-cache-test",
        "timestamp-overflow-test",
        "capf-interrupted-by-user-input-test",
        "capf-bounds-test",
        "file-name-to-uri-test",
        "uri-to-file-name-test",
        "special-char-file-name-test",
        "unicode-chars-content-test",
        "xref-when-tlc-mode-disabled-test",
        "capf-when-tlc-mode-disabled-test",
        "ask-start-server-yes-test",
        "ask-start-server-no-test",
        "multi-server-open-file-test",
        "multi-server-xref-and-revert-test",
        "multi-server-stop-test",
        "multiple-files-same-project-test",
        "cant-use-tlc-mode-test",
        "tlc-change-not-nil-in-before-change-hook-test",
        "tlc-change-nil-in-after-change-hook-test",
        "tlc-full-change-to-something-else",
        "full-did-change-triggered-test",
        "eldoc-test",
        "eldoc-interrupted-test",
        "eldoc-mode-disabled-test",
        "lisp-compile-warnings-test",
        "change-max-log-entry-len-bytes-test",
        "start-server-timeout",
        "error-response",
        "lisp-rust-conversion",
    ];

    for test_name in test_names {
        run_one_test("mode-test.el", test_name);
    }
}

fn run_one_test(file_name: &str, test_name: &str) {
    let mut command = Command::new("emacs");
    command.current_dir("test");
    command.arg("-batch");
    command.arg("-l");
    command.arg("ert");
    command.arg("-l");
    command.arg(file_name);
    command.arg("--eval");
    command.arg(format!("(ert-run-tests-batch-and-exit \"{}\")", test_name));
    command.stdout(Stdio::piped());
    command.stderr(Stdio::piped());

    let child = command.spawn().unwrap();

    let output = child.wait_with_output().unwrap();
    let stderr = String::from_utf8(output.stderr).unwrap();

    // Note: print before asserts, to make debugging possible
    println!("{}", stderr);

    // If no test was run, the exit status is success, so need to check output
    // too
    assert!(stderr.contains("Ran 1 tests, 1 results as expected, 0 unexpected"));

    assert!(output.status.success());
}
