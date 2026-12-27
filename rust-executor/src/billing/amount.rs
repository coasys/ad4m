//! Decimal HoloFuel amounts shared by native services and the database.

/// Decimal precision of the HoloFuel unit, shared with private-network initialization.
pub(crate) const MAX_AMOUNT_DECIMALS: usize = 6;

/// A positive plain decimal: digits, optionally one `.` and up to
/// [`MAX_AMOUNT_DECIMALS`] more digits, not zero. No sign, exponent, spaces or separators.
/// At most 40 characters.
pub fn is_positive_decimal_amount(amount: &str) -> bool {
    if amount.is_empty() || amount.len() > 40 {
        return false;
    }
    let (int, frac) = match amount.split_once('.') {
        Some((i, f)) => (i, Some(f)),
        None => (amount, None),
    };
    let digits = |s: &str| !s.is_empty() && s.bytes().all(|b| b.is_ascii_digit());
    if !digits(int) || frac.is_some_and(|f| !digits(f) || f.len() > MAX_AMOUNT_DECIMALS) {
        return false;
    }
    amount.bytes().any(|b| (b'1'..=b'9').contains(&b))
}

/// Canonical positive decimal, without floating-point rounding: one spelling per value.
pub(crate) fn normalize_payment_amount(amount: &str) -> Option<String> {
    if amount.is_empty() || amount.len() > 40 {
        return None;
    }
    let (integer, fraction) = amount.split_once('.').unwrap_or((amount, ""));
    if integer.is_empty()
        || !integer.bytes().all(|b| b.is_ascii_digit())
        || (amount.contains('.')
            && (fraction.is_empty() || !fraction.bytes().all(|b| b.is_ascii_digit())))
    {
        return None;
    }
    let integer = integer.trim_start_matches('0');
    let integer = if integer.is_empty() { "0" } else { integer };
    let fraction = fraction.trim_end_matches('0');
    let canonical = if fraction.is_empty() {
        integer.to_string()
    } else {
        format!("{integer}.{fraction}")
    };
    is_positive_decimal_amount(&canonical).then_some(canonical)
}
