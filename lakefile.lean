import Lake

open Lake DSL

package krisis where
  version := v!"0.1.0"
  testDriver := "test"

require leansqlite from git "https://github.com/leanprover/leansqlite" @ "v4.37.0"

@[default_target]
lean_lib Krisis

@[default_target]
lean_exe krisis where
  root := `Main

lean_exe test where
  root := `Tests
