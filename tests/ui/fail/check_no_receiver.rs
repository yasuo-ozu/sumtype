use sumtype::announce::announce;

#[announce(announce = ::sumtype::announce, sumtype::check)]
pub trait NoReceiver {
    fn new() -> u8;
}

fn main() {}
