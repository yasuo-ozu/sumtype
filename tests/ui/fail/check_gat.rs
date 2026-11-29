use sumtype::announce::announce;

#[announce(announce = ::sumtype::announce, sumtype::check)]
pub trait Gat {
    type Item<'a>
    where
        Self: 'a;
}

fn main() {}
