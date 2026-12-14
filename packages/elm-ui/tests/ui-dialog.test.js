// When a click on the backdrop closes a dialog (packages/elm-ui/js/ui-dialog.js),
// checked without a browser. A date field's calendar reaches past the dialog's
// edge; a click beside it, or a press on one of its days released beside it,
// lands on the backdrop and closed the dialog with everything typed in it.

const assert = require('assert')
const { OPEN_POPUP, closesOnClick, pressOn } = require('../js/ui-dialog')

// A dialog stand-in: what the press reads of it is whether a calendar is open.
function dialogWith(open) {
    return {
        querySelector: (selector) => {
            assert.strictEqual(selector, OPEN_POPUP)
            return open ? {} : null
        }
    }
}

const dialog = dialogWith(false)
const withCalendar = dialogWith(true)
const day = {}

// Pressed and released on the backdrop, nothing open: the dialog closes.
assert.strictEqual(closesOnClick(pressOn(dialog, dialog), true), true)

// Pressed and released on the backdrop while the calendar was open: the press
// closed the calendar, and the click closes nothing more.
assert.strictEqual(closesOnClick(pressOn(withCalendar, withCalendar), true), false)

// Pressed on a day, released beside the calendar: the click lands on the
// backdrop, and the dialog stays.
assert.strictEqual(closesOnClick(pressOn(withCalendar, day), true), false)
assert.strictEqual(closesOnClick(pressOn(dialog, day), true), false)

// Pressed on the backdrop, released in the dialog: not a click on the backdrop.
assert.strictEqual(closesOnClick(pressOn(dialog, dialog), false), false)

// A click with no press before it is a script's, not the backdrop's.
assert.strictEqual(closesOnClick(null, true), false)

// The calendar is the date field's: flatpickr marks an open one so.
assert.strictEqual(OPEN_POPUP, '.flatpickr-calendar.open')

console.log('ui-dialog: ok')
