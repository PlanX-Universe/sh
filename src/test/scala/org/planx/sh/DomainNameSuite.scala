package org.planx.sh

import org.junit._
import org.junit.Assert._
import org.planx.sh.services.DomainName

/** 5.3: the domain named in the domain file must match the domain the problem
  * requires. Pure contract, no files (guideline §7).
  */
class DomainNameSuite {

  @Test def verifyCaseInsensitiveMatch(): Unit = {
    assertTrue(DomainName.matches("Rover", "rover"))
  }

  @Test def verifyExactMatch(): Unit = {
    assertTrue(DomainName.matches("transport", "transport"))
  }

  @Test def verifyExtendedDomainDoesNotMatch(): Unit = {
    assertFalse(DomainName.matches("rover", "rover-ext"))
  }

  @Test def verifyTransportExtensionDoesNotMatch(): Unit = {
    assertFalse(DomainName.matches("transport", "transport-ext"))
  }

  @Test def verifyTransportExtensionDoesMatchReverse(): Unit = {
    assertFalse(DomainName.matches( "transport-ext","transport"))
  }

  @Test def verifyTransportExtensionDoesNotMatchAlphaNumeric(): Unit = {
    assertFalse(DomainName.matches( "transport123","transport"))
  }

  @Test def verifyTransportExtensionDoesNotMatchAlphaNumericReverse(): Unit = {
    assertFalse(DomainName.matches( "transport","transport123"))
  }

  @Test def verifyNullDomainDoesNotMatch(): Unit = {
    assertFalse(DomainName.matches(null, "rover"))
  }
}
