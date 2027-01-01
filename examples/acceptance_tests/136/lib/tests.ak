use aiken/builtin

test call_choose_data_directly() {
  builtin.choose_data(
    builtin.i_data(0),
    fn() { 1 },
    fn() { 2 },
    fn() { 3 },
    fn() { 4 },
    fn() { 5 },
  )() == 4
}

test call_choose_data_bound() {
  let g =
    builtin.choose_data(
      builtin.i_data(0),
      fn() { 1 },
      fn() { 2 },
      fn() { 3 },
      fn() { 4 },
      fn() { 5 },
    )
  g() == 4
}

test call_if_then_else_directly() {
  builtin.if_then_else(True, fn() { 1 }, fn() { 2 })() == 1
}

test call_choose_list_directly() {
  builtin.choose_list([], fn() { 1 }, fn() { 2 })() == 1
}
