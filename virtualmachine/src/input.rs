//!
//! Keyboard and mouse: the events come from the window, or from a script when there is no window.
//! The programs never see the events, they read the resulting state with syscalls.
//!
use std::collections::{HashSet, VecDeque};

/// Key presses kept while the program does not read them, the oldest ones are then forgotten
const MAX_PRESSED_KEYS: usize = 16;

/// The codes are the same as in the standard library (Keyboard.cool and Mouse.cool)
#[derive(PartialEq, Debug, Clone, Copy)]
pub enum InputEvent {
    KeyDown(u8),
    KeyUp(u8),
    MouseMove(u32, u32),
    MouseDown(u8),
    MouseUp(u8),
    CloseWindow,
}

#[derive(Default)]
pub struct InputState {
    keys_down: HashSet<u8>,
    pressed_keys: VecDeque<u8>, // not yet read by the program
    buttons_down: HashSet<u8>,
    clicked_buttons: HashSet<u8>, // not yet read by the program
    mouse_position: (u32, u32),
    window_closed: bool,
}

impl InputState {
    pub fn apply(&mut self, event: InputEvent) {
        match event {
            InputEvent::KeyDown(key) => {
                if self.keys_down.insert(key) {
                    if self.pressed_keys.len() == MAX_PRESSED_KEYS {
                        self.pressed_keys.pop_front();
                    }
                    self.pressed_keys.push_back(key);
                }
            }
            InputEvent::KeyUp(key) => {
                self.keys_down.remove(&key);
            }
            InputEvent::MouseMove(x, y) => self.mouse_position = (x, y),
            InputEvent::MouseDown(button) => {
                if self.buttons_down.insert(button) {
                    self.clicked_buttons.insert(button);
                }
            }
            InputEvent::MouseUp(button) => {
                self.buttons_down.remove(&button);
            }
            InputEvent::CloseWindow => self.window_closed = true,
        }
    }

    /// Update the keys from the ones being held, the changes are converted to events
    pub fn set_keys_down(&mut self, keys: HashSet<u8>) {
        for key in self.keys_down.clone().difference(&keys) {
            self.apply(InputEvent::KeyUp(*key));
        }
        for key in keys {
            self.apply(InputEvent::KeyDown(key)); // ignored if it was already down
        }
    }

    pub fn is_key_down(&self, key: u32) -> bool {
        self.keys_down.iter().any(|k| u32::from(*k) == key)
    }

    /// Oldest key press not yet returned
    pub fn next_key(&mut self) -> Option<u8> {
        self.pressed_keys.pop_front()
    }

    pub fn is_button_down(&self, button: u32) -> bool {
        self.buttons_down.iter().any(|b| u32::from(*b) == button)
    }

    /// True if the button was pressed since the last call, even if it is already released
    pub fn take_click(&mut self, button: u32) -> bool {
        u8::try_from(button).is_ok_and(|b| self.clicked_buttons.remove(&b))
    }

    pub fn mouse_position(&self) -> (u32, u32) {
        self.mouse_position
    }

    pub fn is_window_closed(&self) -> bool {
        self.window_closed
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_keys() {
        let mut input = InputState::default();
        input.set_keys_down(HashSet::from([65]));
        input.set_keys_down(HashSet::from([65, 66])); // 65 is held: no new press
        input.set_keys_down(HashSet::from([66]));
        assert!(!input.is_key_down(65));
        assert!(input.is_key_down(66));
        assert!(!input.is_key_down(66 + 256));
        assert_eq!(input.next_key(), Some(65));
        assert_eq!(input.next_key(), Some(66));
        assert_eq!(input.next_key(), None);
    }

    #[test]
    fn test_oldest_keys_are_forgotten() {
        let mut input = InputState::default();
        for key in 0..20 {
            input.apply(InputEvent::KeyDown(key));
        }
        assert_eq!(input.next_key(), Some(4));
    }

    #[test]
    fn test_click() {
        let mut input = InputState::default();
        input.apply(InputEvent::MouseDown(1));
        assert!(input.is_button_down(1));
        input.apply(InputEvent::MouseUp(1));
        assert!(!input.is_button_down(1));
        assert!(!input.take_click(2));
        assert!(input.take_click(1)); // released, but not yet seen by the program
        assert!(!input.take_click(1));
    }
}
