use sumtype::announce::announce;

#[announce(announce = ::sumtype::announce, sumtype::check)]
pub trait LifetimeSuper: 'static {}

fn main() {}
