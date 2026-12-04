// SPDX-License-Identifier: Apache-2.0 OR MIT

// See also `maybe` test in test.rs

// The following is a case where #[ext] is not used. The behavior should match in both cases.

trait T2 {
    fn f(&self);
}
impl<T> T2 for T
where
    Self: ?Sized,
{
    //~^^ ERROR `?Trait` bounds are only permitted at the point where a type parameter is declared
    fn f(&self) {}
}

trait T3 {
    fn f(&self);
}
impl<T: ?Sized> T3 for T // Ok
{
    fn f(&self) {}
}

trait T4 {
    fn f(&self);
}
impl<T> T4 for T
where
    T: ?Sized, // Ok
{
    fn f(&self) {}
}

fn main() {}
