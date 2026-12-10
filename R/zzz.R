.onLoad <- function(libname, pkgname) {
  # Registers the S7 methods defined on generics from other packages
  # (`stats::update()`, `print()`).
  S7::methods_register()
}
