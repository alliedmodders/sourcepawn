#include <shell>

// A null literal passed through a legacy variadic tail has no formal to
// coerce against. It must encode as a plain zero cell (matching CoerceNull's
// behavior for non-heap formals), not as a TopObject-typed temp slot.
// Before the fix, spcomp synthesized a cb::kTopObject local and a
// Reference(TopObject) value for this position.

public main()
{
    printf("%d\n", null);
}
