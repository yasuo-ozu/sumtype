use sumtype::announce::announce;

pub trait Base {}

#[announce(announce = ::sumtype::announce, sumtype::check)]
pub trait Sub: Base {}

fn main() {}
