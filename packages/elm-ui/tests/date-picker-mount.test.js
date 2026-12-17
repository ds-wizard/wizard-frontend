// The date field mounted in jsdom with a phone's user agent.
//
// flatpickr recognizes a phone by its user agent and, unless told not to, puts
// the browser's native input in place of its own calendar. The element's setup
// then failed on every render: no calendar to label, the setup threw, flatpickr
// returned an empty array in place of a picker, and the field was a bare text
// box that never told the app anything was typed into it.

const assert = require('assert')
const jsdom = require('jsdom')

const IPHONE =
    'Mozilla/5.0 (iPhone; CPU iPhone OS 18_1 like Mac OS X) AppleWebKit/605.1.15 ' +
    '(KHTML, like Gecko) Version/18.1 Mobile/15E148 Safari/604.1'

const dom = new jsdom.JSDOM('<!doctype html><html><body></body></html>', {
    resources: new jsdom.ResourceLoader({ userAgent: IPHONE }),
    pretendToBeVisual: true
})
const { window } = dom

// What the module and flatpickr look up as globals.
for (const name of ['window', 'document', 'navigator', 'HTMLElement', 'customElements', 'CustomEvent', 'Node', 'requestAnimationFrame']) {
    Object.defineProperty(global, name, { value: name === 'window' ? window : window[name], configurable: true, writable: true })
}

// flatpickr reports a failed setup with console.error and carries on.
const errors = []
const consoleError = console.error
console.error = (...args) => errors.push(args)

require('../js/date-picker')

assert.ok(/iPhone/.test(navigator.userAgent), 'the run must look like a phone to flatpickr')

const VALUES = {
    date: '2026-12-17',
    datetime: '2026-12-17T09:30:00.000Z',
    time: '09:30'
}

for (const mode of Object.keys(VALUES)) {
    const element = document.createElement('ui-date-picker')
    element.setAttribute('mode', mode)
    element.setAttribute('input-id', 'field-' + mode)
    element.setAttribute('label', 'Field ' + mode)
    element.pickerValue = VALUES[mode]

    assert.doesNotThrow(() => document.body.appendChild(element), `${mode}: mounting must not throw`)
    assert.deepStrictEqual(errors, [], `${mode}: flatpickr must not report a failed setup`)

    const instance = element._instance
    assert.ok(instance && !Array.isArray(instance) && typeof instance.setDate === 'function', `${mode}: a picker, not an empty array`)
    assert.strictEqual(instance.isMobile, false, `${mode}: flatpickr's own picker, not the native input`)

    const calendar = instance.calendarContainer
    assert.ok(calendar, `${mode}: a calendar is built`)
    assert.strictEqual(calendar.getAttribute('role'), 'dialog')
    assert.strictEqual(calendar.id, 'field-' + mode + '-calendar')

    // The stored value is shown, in the input the reader sees.
    const input = element.querySelector('#field-' + mode)
    assert.ok(input, `${mode}: the visible input carries the id`)
    assert.ok(input.value, `${mode}: the stored value is shown`)
    assert.strictEqual(input.readOnly, false, `${mode}: typeable`)

    // A value set from the outside does not loop back, and one the reader
    // picks reaches the app.
    let changes = 0
    element.addEventListener('uiDatePickerChanged', () => changes++)
    assert.doesNotThrow(() => { element.pickerValue = '' })
    assert.strictEqual(changes, 0)
    instance.setDate(VALUES[mode], true)
    assert.strictEqual(changes, 1, `${mode}: a change is sent to the app`)
    assert.ok(element.pickerValue, `${mode}: the element carries the new value`)

    assert.doesNotThrow(() => element.remove(), `${mode}: leaving the page must not throw`)
    assert.strictEqual(element._instance, null)
    assert.deepStrictEqual(errors, [], `${mode}: nothing reported along the way`)
}

console.error = consoleError
console.log('ui date picker on a phone OK')
window.close()
