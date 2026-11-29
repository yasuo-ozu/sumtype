use sumtype::announce::announce;

#[announce(announce = ::sumtype::announce, sumtype::check)]
pub trait MyEq: ::core::cmp::Eq {}

fn main() {}
