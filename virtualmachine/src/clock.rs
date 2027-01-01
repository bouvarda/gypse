//!
//! Time seen by a program
//!
use std::collections::VecDeque;
use std::thread;
use std::time::{Duration, Instant};

use crate::input::InputEvent;

/// Input events of a program without a window, with their time in milliseconds (in ascending order)
pub type InputScript = Vec<(u32, InputEvent)>;

pub enum Clock {
    Real(Instant),
    /// The time only advances when the program sleeps, which is immediate:
    /// the execution is fast and always gives the same result
    Virtual { now: u32, script: VecDeque<(u32, InputEvent)> },
}

impl Clock {
    pub fn real() -> Clock {
        Clock::Real(Instant::now())
    }

    pub fn scripted(script: InputScript) -> Clock {
        Clock::Virtual { now: 0, script: script.into() }
    }

    /// Milliseconds since the start of the program
    pub fn now(&self) -> u32 {
        match self {
            Clock::Real(start) => start.elapsed().as_millis() as u32,
            Clock::Virtual { now, .. } => *now,
        }
    }

    pub fn sleep(&mut self, duration: u32) {
        match self {
            Clock::Real(_) => thread::sleep(Duration::from_millis(u64::from(duration))),
            Clock::Virtual { now, .. } => *now = now.saturating_add(duration),
        }
    }

    /// Next event of the script, if its time has come
    pub fn next_event(&mut self) -> Option<InputEvent> {
        match self {
            Clock::Virtual { now, script } if script.front().is_some_and(|(time, _)| time <= now) => {
                script.pop_front().map(|(_, event)| event)
            }
            _ => None,
        }
    }
}
