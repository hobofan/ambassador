//! Ensures that deriving `Delegate` on a single-variant enum doesn't
//! generate an unused `Match*` helper trait (`dead_code` warning).
#![deny(dead_code)]

use ambassador::{delegatable_trait, Delegate};

#[delegatable_trait]
pub trait Shout {
    fn shout(&self, input: &str) -> String;
}

pub struct Cat;
impl Shout for Cat {
    fn shout(&self, input: &str) -> String {
        format!("meow {input}")
    }
}

#[derive(Delegate)]
#[delegate(Shout)]
pub enum OneVariant {
    Cat(Cat),
}

#[test]
fn works() {
    assert_eq!(OneVariant::Cat(Cat).shout("hi"), "meow hi");
}
