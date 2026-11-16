using Progress.Json.ObjectModel.JsonObject.

subscribe to 'preCompile' anywhere.
subscribe to 'postCompile' anywhere.
// subscribe to 'preCompileBuffer' anywhere.
// subscribe to 'postCompileBuffer' anywhere.

procedure preCompile:
  define input  parameter hookCtx  as JsonObject no-undo.
  define output parameter hookRslt as JsonObject no-undo.

  log-manager:write-message(substitute("preCompile &1 -- &2", hookCtx:getCharacter("sourceFile"), hookCtx:getCharacter("sourceDir"))).

  // Visible in the problems view
  // run hookInfo in source-procedure (789, 1, search(hookCtx:getCharacter("sourceFile")), "Info message"). /* Err num, line number, absolute file name, message */
  run hookWarning in source-procedure (456, 2, search(hookCtx:getCharacter("sourceFile")), "Warning message"). /* Err num, line number, absolute file name, message */
  run hookError in source-procedure (123, 3, search(hookCtx:getCharacter("sourceFile")), "Error message"). /* Err num, line number, absolute file name, message */

  // Output object is optional. If not set, compilation is executed normally.
  // Status:
  // 0 -> Don't cancel compilation
  // 1 -> deprecated, use hookWarning + return value 4
  // 2 -> deprecated, use hookError + return value 4
  // 3 -> Handled by hook, compilation success
  // 4 -> Handled by hook, compilation failure
  hookRslt = new JsonObject().
  hookRslt:Add("status", 0).

end procedure.

procedure postCompile:
  define input  parameter hookCtx  as JsonObject no-undo.
  define output parameter hookRslt as JsonObject no-undo.

  // Nothing
end procedure.
