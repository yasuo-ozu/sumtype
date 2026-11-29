use sumtype::{announce::announce, sumtype};

#[announce(announce = ::sumtype::announce, sumtype::check)]
pub trait NoReceiver {
    fn new() -> u8;
}

#[sumtype(NoReceiver)]
fn make() -> impl NoReceiver {
    sumtype!(())
}

fn main() {}
