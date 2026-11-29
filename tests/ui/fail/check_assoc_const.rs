use sumtype::announce::announce;

#[announce(announce = ::sumtype::announce, sumtype::check)]
pub trait HasConst {
    const N: usize;
}

fn main() {}
