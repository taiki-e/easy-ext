// SPDX-License-Identifier: Apache-2.0 OR MIT

// See also `maybe` test in test.rs

// The following is a case where #[ext] is not used. The behavior should match in both cases.

trait T1
where
    Self: ?Sized,
{
    //~^^ ERROR `?Trait` bounds are only permitted at the point where a type parameter is declared
    fn f(&self);
}

fn main() {}
