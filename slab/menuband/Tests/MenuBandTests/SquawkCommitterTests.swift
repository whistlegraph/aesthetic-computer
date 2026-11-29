import XCTest
@testable import MenuBand

final class SquawkCommitterTests: XCTestCase {
    func testTypesNothingUntilAWordHasSettled() {
        var c = SquawkCommitter()
        XCTAssertEqual(c.partial("send"), "")
        XCTAssertEqual(c.partial("send the"), "")
    }

    func testTypesEachSettledWordOnceAndHoldsTheTailBack() {
        var c = SquawkCommitter()
        _ = c.partial("send")
        _ = c.partial("send the")
        // "send" has read the same twice more and two words stand after it.
        XCTAssertEqual(c.partial("send the male"), "send")
        // "male" became "mail": the tail is still held back, "the" settles.
        XCTAssertEqual(c.partial("send the mail to"), " the")
        XCTAssertEqual(c.partial("send the mail to"), "")
    }

    func testARevisedTailIsNeverTypedEarly() {
        var c = SquawkCommitter()
        var typed = ""
        for guess in ["send", "send the", "send the male", "send the mail", "send the mail to max"] {
            typed += c.partial(guess)
        }
        XCTAssertFalse(typed.contains("male"))
        typed += c.finish("Send the mail to Max.")
        XCTAssertEqual(typed, "send the mail to Max.")
    }

    func testFinishTypesEverythingWhenNothingSettled() {
        var c = SquawkCommitter()
        _ = c.partial("hello")
        XCTAssertEqual(c.finish("Hello goodbye"), "Hello goodbye")
    }

    func testFinishAddsNothingWhenAllWasTyped() {
        var c = SquawkCommitter(holdBack: 0, settle: 1)
        _ = c.partial("one two")
        XCTAssertEqual(c.partial("one two"), "one two")
        XCTAssertEqual(c.finish("one two"), "")
    }
}
