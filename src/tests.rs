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

use std::fs;
use std::sync::OnceLock;
use std::sync::{Mutex, MutexGuard};
use std::time::Duration;

use crate::logger::{set_log_file_name, start_thread};

const TEST_LOG_FILE_NAME: &str = "test/logs/cargo_tests.log";
static MUTEX: Mutex<()> = Mutex::new(());
static TEST_INIT: OnceLock<()> = OnceLock::new();

// The logger is shared by all unit tests. This ensures it's initalized
// only once and that multiple tests don't log at the same time.
pub fn test_init() -> MutexGuard<'static, ()> {
    TEST_INIT.get_or_init(|| {
        start_thread();
        set_log_file_name(TEST_LOG_FILE_NAME);
    });

    let lock = MUTEX.lock().unwrap();

    // Clean up the file for each test
    // TODO: Removing it causes issues. Is it a product bug?
    // In general, need to have better end-to-end tests of the log file option.
    let _ = std::fs::write(TEST_LOG_FILE_NAME, "");

    lock
}

pub fn read_log_file() -> String {
    // Sleep so that file has been written
    std::thread::sleep(Duration::from_millis(100));
    fs::read_to_string(TEST_LOG_FILE_NAME).unwrap()
}

