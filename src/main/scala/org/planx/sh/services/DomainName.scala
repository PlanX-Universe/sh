package org.planx.sh.services

/** Case-insensitive comparison of the domain a domain file declares against the
  * domain a problem file requires (`(:domain …)`). 5.3: they must name the same
  * domain. Null-safe on the left side so a missing declared name is a mismatch,
  * not a crash.
  */
object DomainName {
  def matches(domain: String, problemDomain: String): Boolean =
    domain != null && domain.equalsIgnoreCase(problemDomain)
}
