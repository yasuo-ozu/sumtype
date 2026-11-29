use sumtype::{announce::announce, sumtype};

sumtype::announce::define_repeater!(crate::__repeater);

pub trait Base {}

// A repeater carries types only. announce does not report a relative trait path at the
// definition then; `#[sumtype]` reports it where the trait is used.
#[announce(announce = ::sumtype::announce, repeater = crate::__repeater)]
pub trait Sub: Base {
    fn sub(&self) -> u8;
}

impl Base for u8 {}
impl Sub for u8 {
    fn sub(&self) -> u8 {
        *self
    }
}
impl Base for u16 {}
impl Sub for u16 {
    fn sub(&self) -> u8 {
        0
    }
}

#[sumtype(Sub)]
fn f(b: bool) -> impl Sub {
    if b {
        sumtype!(1u8)
    } else {
        sumtype!(1u16)
    }
}

fn main() {}
