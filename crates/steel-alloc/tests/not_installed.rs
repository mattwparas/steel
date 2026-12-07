// Dispatch is not the global allocator in this binary
use steel_alloc::{installed, try_reserve, unscoped, Budget, BudgetError};

#[test]
fn no_budget_can_be_made() {
    assert!(!installed());
    assert_eq!(Budget::new(None).unwrap_err(), BudgetError::NotInstalled);
}

#[test]
fn unscoped_and_try_reserve_still_work() {
    let v = unscoped(|| vec![1u8; 10]);
    assert_eq!(v.len(), 10);
    assert!(try_reserve(usize::MAX).is_ok());
}
