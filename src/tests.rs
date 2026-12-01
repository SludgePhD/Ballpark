use core::sync::atomic::{AtomicU32, Ordering};

use crate::{assert_approx_eq, assert_approx_ne, debug_assert_approx_eq, debug_assert_approx_ne};

#[test]
#[should_panic(expected = "assertion `left == right` failed")]
fn fail_eq() {
    assert_approx_eq!(1.0, 2.0,);
}

#[test]
#[should_panic(expected = "my message 123")]
fn fail_eq_msg() {
    assert_approx_eq!(1.0, 2.0, "my message {}", 123,);
}

#[test]
#[cfg_attr(
    debug_assertions,
    should_panic(expected = "assertion `left == right` failed")
)]
fn debug_fail_eq() {
    debug_assert_approx_eq!(1.0, 2.0,);
}

#[test]
#[cfg_attr(debug_assertions, should_panic(expected = "my message 123"))]
fn debug_fail_eq_msg() {
    debug_assert_approx_eq!(1.0, 2.0, "my message {}", 123,);
}

#[test]
#[should_panic(expected = "assertion `left != right` failed")]
fn fail_ne() {
    assert_approx_ne!(1.0, 1.0,);
}

#[test]
#[should_panic(expected = "my message 123")]
fn fail_ne_msg() {
    assert_approx_ne!(1.0, 1.0, "my message {}", 123,);
}

#[test]
#[cfg_attr(
    debug_assertions,
    should_panic(expected = "assertion `left != right` failed")
)]
fn debug_fail_ne() {
    debug_assert_approx_ne!(1.0, 1.0,);
}

#[test]
#[cfg_attr(debug_assertions, should_panic(expected = "my message 123"))]
fn debug_fail_ne_msg() {
    debug_assert_approx_ne!(1.0, 1.0, "my message {}", 123,);
}

/// Tests for the (undesirable) fact that the `debug_*` macros currently *always*
/// have to evaluate their arguments, unlike `debug_assert_eq!` from libstd.
#[test]
fn debug_side_effects() {
    static COUNT: AtomicU32 = AtomicU32::new(0);
    fn side_effect<T>(t: T) -> T {
        COUNT.fetch_add(1, Ordering::Relaxed);
        t
    }

    debug_assert_approx_eq!(side_effect(1.001), side_effect(1.0)).rel(0.01);
    assert_eq!(COUNT.load(Ordering::Relaxed), 2);
}

#[test]
#[should_panic(expected = "my message: test")]
fn assertion_message_fmt_move() {
    let msg = "test";
    assert_approx_eq!(1.0, 2.0, "my message: {msg}")
        .abs(0.5)
        .ulps(1);
}

#[test]
fn ignore() {
    assert_approx_eq!(0.0, 1.0).ignore();
}

#[test]
fn rel() {
    assert_approx_eq!(1.0, 1.001).rel(0.01);
    assert_approx_ne!(1.0, -1.0).rel(1.999);
    assert_approx_eq!(1.0, -1.0).rel(2.0);
    assert_approx_eq!(0.0, 0.00001).rel(1.0);

    assert_approx_ne!(-f32::MAX, f32::MAX).rel(1.0);
    assert_approx_ne!(-f32::MAX, f32::MAX).rel(1.5);
    assert_approx_ne!(-f32::MAX, f32::MAX).rel(1.999);
    assert_approx_eq!(-f32::MAX, f32::MAX).rel(2.0); // 2 and above: equal
    assert_approx_eq!(-f32::MAX, f32::MAX).rel(20.0);
    assert_approx_eq!(-f32::MAX, f32::MAX).rel(2_000_000.0);
    assert_approx_eq!(-f32::MAX, f32::MAX).rel(f32::MAX);

    assert_approx_ne!(-f64::MAX, f64::MAX).rel(1.999);
    assert_approx_eq!(-f64::MAX, f64::MAX).rel(2.0);
    assert_approx_eq!(-f64::MAX, f64::MAX).rel(200.0);
    assert_approx_eq!(-f64::MAX, f64::MAX).rel(f64::MAX);
    assert_approx_eq!(-f64::MAX, f64::MAX).rel(f64::INFINITY);

    // A tolerance one ULP below the exact threshold must not be rounded up to the threshold.
    let almost_two = f32::from_bits(2.0_f32.to_bits() - 1);
    assert_approx_ne!(-f32::MAX, f32::MAX).rel(almost_two);
    let almost_two = f64::from_bits(2.0_f64.to_bits() - 1);
    assert_approx_ne!(-f64::MAX, f64::MAX).rel(almost_two);

    // Exactly equal values are equal even for an infinite tolerance.
    assert_approx_eq!(f32::MAX, f32::MAX).rel(f32::INFINITY);
    assert_approx_eq!(0.0_f32, -0.0_f32).rel(f32::INFINITY);
}

#[test]
fn around_zero() {
    let nearly_zero = f32::from_bits(1);
    assert!(nearly_zero > 0.0);
    assert!(nearly_zero < 1e-40);

    let neg_nearly_zero = f32::from_bits((-0.0_f32).to_bits() | 1);
    assert!(neg_nearly_zero < 0.0);
    assert!(neg_nearly_zero > -1e-40);

    assert_approx_eq!(nearly_zero, neg_nearly_zero).abs(1e-44);
    assert_approx_eq!(nearly_zero, neg_nearly_zero).ulps(2);
    assert_approx_ne!(nearly_zero, neg_nearly_zero).ulps(1);
    assert_approx_eq!(0.0, neg_nearly_zero).ulps(1);
    assert_approx_ne!(0.0, neg_nearly_zero).ulps(0);
}

#[test]
fn epsilon() {
    assert_approx_eq!(1.0, 1.0 + f32::EPSILON);
    assert_approx_eq!(1.0, 1.0 + f32::EPSILON).ulps(1);
    assert_approx_ne!(1.0, 1.0 + f32::EPSILON).ulps(0);
}

#[test]
fn negative() {
    assert_approx_ne!(1.0, -1.0);
    assert_approx_ne!(1.0, -1.0).abs(1.0);
    assert_approx_eq!(1.0, -1.0).abs(2.0);
    assert_approx_eq!(-1.0, -1.0).abs(0.0);
    assert_approx_eq!(-1.0, -1.0).rel(0.0);
    assert_approx_eq!(-1.0, -1.0).ulps(0);
}

#[test]
fn nan() {
    assert_approx_ne!(f32::NAN, f32::NAN).abs(0.0);
    assert_approx_ne!(f32::NAN, f32::NAN).rel(0.0);
    assert_approx_ne!(f32::NAN, f32::NAN).ulps(0);
    assert_approx_ne!(f32::NAN, f32::NAN).abs(4.0);
    assert_approx_ne!(f32::NAN, f32::NAN).rel(4.0);
    assert_approx_ne!(f32::NAN, f32::NAN).ulps(400);
    assert_approx_ne!(f32::NAN, f32::NAN).abs(f32::INFINITY);
    assert_approx_ne!(f32::NAN, f32::NAN).rel(f32::INFINITY);
    assert_approx_ne!(f32::NAN, f32::NAN).ulps(u32::MAX);

    assert_approx_ne!(f32::NAN, 0.0).abs(0.0);
    assert_approx_ne!(f32::NAN, 0.0).rel(0.0);
    assert_approx_ne!(f32::NAN, 0.0).ulps(0);
    assert_approx_ne!(f32::NAN, 0.0).abs(4.0);
    assert_approx_ne!(f32::NAN, 0.0).rel(4.0);
    assert_approx_ne!(f32::NAN, 0.0).ulps(400);
    assert_approx_ne!(f32::NAN, 0.0).abs(f32::INFINITY);
    assert_approx_ne!(f32::NAN, 0.0).rel(f32::INFINITY);
    assert_approx_ne!(f32::NAN, 0.0).ulps(u32::MAX);
}

#[test]
fn inf() {
    // Same-sign infinities are always equal.
    assert_approx_eq!(f32::INFINITY, f32::INFINITY).abs(0.0);
    assert_approx_eq!(f32::INFINITY, f32::INFINITY).rel(0.0);
    assert_approx_eq!(f32::INFINITY, f32::INFINITY).ulps(0);
    assert_approx_eq!(-f32::INFINITY, -f32::INFINITY).abs(0.0);
    assert_approx_eq!(-f32::INFINITY, -f32::INFINITY).rel(0.0);
    assert_approx_eq!(-f32::INFINITY, -f32::INFINITY).ulps(0);

    // For absolute comparisons, opposing-sign infinities are only equal with an infinite tolerance
    assert_approx_ne!(f32::INFINITY, -f32::INFINITY).abs(f32::MAX);
    assert_approx_ne!(-f32::INFINITY, f32::INFINITY).abs(f32::MAX);
    assert_approx_eq!(f32::INFINITY, -f32::INFINITY).abs(f32::INFINITY);
    assert_approx_eq!(-f32::INFINITY, f32::INFINITY).abs(f32::INFINITY);

    // `MAX` and `INFINITY` are infinitely far apart.
    assert_approx_ne!(f32::INFINITY, f32::MAX).abs(f32::MAX);
    assert_approx_ne!(f32::MAX, f32::INFINITY).abs(f32::MAX);
    assert_approx_eq!(f32::INFINITY, f32::MAX).abs(f32::INFINITY);
    assert_approx_eq!(f32::MAX, f32::INFINITY).abs(f32::INFINITY);

    // `MAX` and `INFINITY` are exactly one ULP apart.
    assert_approx_ne!(f32::MAX, f32::INFINITY).ulps(0);
    assert_approx_eq!(f32::MAX, f32::INFINITY).ulps(1);
    assert_approx_eq!(f32::MAX, f32::INFINITY).ulps(u32::MAX);

    // `MAX` and `INFINITY` have a relative difference of 1.0.
    assert_approx_ne!(f32::MAX, f32::INFINITY).rel(0.01);
    assert_approx_ne!(f32::MAX, f32::INFINITY).rel(0.999);
    assert_approx_ne!(-f32::MAX, -f32::INFINITY).rel(0.999);
    assert_approx_eq!(f32::MAX, f32::INFINITY).rel(1.0);
    assert_approx_eq!(-f32::MAX, -f32::INFINITY).rel(1.0);
    assert_approx_eq!(f32::MAX, f32::INFINITY).rel(2.0);
    assert_approx_eq!(-f32::MAX, -f32::INFINITY).rel(2.0);

    // Infinities with opposing signs have a relative difference of 2.0
    // (just like all other non-zero values with opposing signs)
    assert_approx_ne!(-f32::INFINITY, f32::INFINITY).rel(1.999);
    assert_approx_eq!(-f32::INFINITY, f32::INFINITY).rel(2.0);
    assert_approx_eq!(-f32::INFINITY, f32::INFINITY).rel(f32::INFINITY);
}

#[test]
fn temporary() {
    // Test for the behavior in https://github.com/brendanzab/approx/issues/71
    let x = &[0.0];
    assert_eq!(vec![0.0].as_slice(), x);
    assert_approx_eq!(vec![0.0].as_slice(), x);
}

#[test]
fn tuples() {
    assert_approx_eq!((0.0,), (0.0,)).rel(0.0);
    assert_approx_eq!((0.0, 1.0), (0.0, 1.0)).rel(0.0);

    assert_approx_eq!(
        (0.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0, 10.0, 11.0),
        (0.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0, 10.0, 11.0),
    )
    .rel(0.0);
    assert_approx_ne!(
        (0.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0, 10.0, 11.0),
        (0.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0, 10.0, 11.1),
    )
    .rel(0.0);
    assert_approx_ne!(
        (0.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0, 10.0, 11.0),
        (0.1, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0, 10.0, 11.0),
    )
    .rel(0.0);
}
