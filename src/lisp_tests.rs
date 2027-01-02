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

pub fn run_one_test(file_name: &str, test_name: &str) {
    let mut command = Command::new("emacs");
    command.current_dir("test");
    command.arg("-batch");
    command.arg("-l");
    command.arg("ert");
    command.arg("--eval");
    command.arg(format!("(setq test-file-name \"{}\")", file_name));
    command.arg("--eval");
    command.arg(format!("(setq test-case-name \"{}\")", test_name));
    command.arg("-l");
    command.arg("common.el");
    command.arg("-l");
    command.arg(file_name);
    command.arg("--eval");
    command.arg(format!("(ert-run-tests-batch-and-exit \"{}\")", test_name));
    command.stdout(Stdio::piped());
    command.stderr(Stdio::piped());

    let child = command.spawn().unwrap();

    let output = child.wait_with_output().unwrap();
    let stderr = String::from_utf8(output.stderr).unwrap();
    let stdout = String::from_utf8(output.stdout).unwrap();

    // Note: print before asserts, to make debugging possible
    println!("stderr\n {}", stderr);
    println!("stdout\n{}", stdout);

    // If no test was run, the exit status is success, so need to check output
    // too
    assert!(stderr.contains("Ran 1 tests, 1 results as expected, 0 unexpected"));

    assert!(output.status.success());
}
