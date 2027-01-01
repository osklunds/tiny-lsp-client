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
    // todo: piped stdout/stderr and display in the end.

    let mut command = Command::new("emacs");
    command.current_dir("test");
    command.arg("-batch");
    command.arg("-l");
    command.arg("ert");
    command.arg("-l");
    command.arg("mode-test.el");
    command.arg("--eval");
    command.arg("(ert-run-tests-batch-and-exit \"start-server-hooks-test\")");
    command.stdout(Stdio::piped());
    command.stderr(Stdio::piped());

    let child = command.spawn().unwrap();

    let output = child.wait_with_output().unwrap();
    let stderr = String::from_utf8(output.stderr).unwrap();

    // Note: print before asserts, to make debugging possible
    println!("{}", stderr);
    
    // If no test was run, the exit status is success, so need to check this
    // too
    assert!(stderr.contains("Ran 1 tests, 1 results as expected, 0 unexpected"));

    assert!(output.status.success());

}
