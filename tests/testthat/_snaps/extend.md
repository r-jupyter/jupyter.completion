# completions that aren't valid are errors

    Code
      register_completion(1, function(context) NULL)
    Condition
      Error in `register_completion()`:
      ! `fun` must be the name of a function, not a number.
    Code
      register_completion("f", "g")
    Condition
      Error in `register_completion()`:
      ! `handler` must be a function or `NULL`, not a string.
    Code
      check_items(1)
    Condition
      Error in `check_items()`:
      ! Completions must come from `completion_items()`, not be a number.

