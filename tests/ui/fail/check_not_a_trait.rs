use sumtype::announce::announce;

#[announce(announce = ::sumtype::announce, sumtype::check)]
pub struct NotATrait;

fn main() {}
