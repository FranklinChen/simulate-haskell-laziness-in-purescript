// @ts-check
// Foreign implementation for Page.purs, which documents these functions.
//
// PureScript represents an `Effect` as a function of no arguments. A function with
// several arguments takes them one at a time.

/** @typedef {() => void} Action */

/** @param {string} selector @returns {Element} */
const find = (selector) => {
  const element = document.querySelector(selector);
  if (element === null) throw new Error(`The page has no ${selector}`);
  return element;
};

/** @param {Element} stepper @returns {HTMLInputElement[]} */
const steps = (stepper) => Array.from(stepper.querySelectorAll("input"));

/** On a narrow screen, keep what is new in view: the box that changed in the diagram,
 * and the newest column of the timeline.
 * @param {Element} stepper @param {number} step */
const reveal = (stepper, step) => {
  const [diagram, timeline] = stepper
    .querySelectorAll("figure")
    [step].querySelectorAll(".scrollable");
  const changed = Array.from(diagram.querySelectorAll(".box.changed")).at(-1);
  if (changed) {
    const overhang = changed.getBoundingClientRect().right - diagram.getBoundingClientRect().right;
    diagram.scrollLeft += overhang + 16;
  }
  const newest = (timeline.scrollWidth * (step + 1)) / steps(stepper).length;
  timeline.scrollLeft = newest - timeline.clientWidth;
};

export const steppersIn = (/** @type {string} */ selector) => () =>
  Array.from(find(selector).querySelectorAll(".stepper"));

export const stepCount = (/** @type {Element} */ stepper) => () => steps(stepper).length;

export const selectedStep = (/** @type {Element} */ stepper) => () =>
  steps(stepper).findIndex((step) => step.checked);

export const selectStep =
  (/** @type {Element} */ stepper) => (/** @type {number} */ index) => () => {
    steps(stepper)[index].checked = true;
    reveal(stepper, index);
  };

export const onChosen = (/** @type {Element} */ stepper) => (/** @type {Action} */ action) => () =>
  steps(stepper).forEach((step, index) =>
    step.addEventListener("change", () => {
      reveal(stepper, index);
      action();
    }),
  );

export const addButton =
  (/** @type {Element} */ stepper) => (/** @type {string} */ label) => (/** @type {Action} */ action) => () => {
    const button = document.createElement("button");
    button.type = "button";
    button.textContent = label;
    button.addEventListener("click", action);
    stepper.insertBefore(button, stepper.querySelector(".frames"));
    return button;
  };

export const setLabel = (/** @type {Element} */ button) => (/** @type {string} */ label) => () => {
  button.textContent = label;
};

export const schedule = (/** @type {number} */ milliseconds) => (/** @type {Action} */ action) => () =>
  setTimeout(action, milliseconds);

export const cancel = (/** @type {number} */ timer) => () => clearTimeout(timer);

// The HTML comes from Markup.purs, which escapes all text.
export const replaceContent = (/** @type {string} */ selector) => (/** @type {string} */ html) => () => {
  find(selector).innerHTML = html;
};

export const onClick =
  (/** @type {string} */ selector) => (/** @type {(index: number) => Action} */ action) => () =>
    document
      .querySelectorAll(selector)
      .forEach((element, index) => element.addEventListener("click", () => action(index)()));

export const onSelect =
  (/** @type {string} */ selector) => (/** @type {(index: number) => Action} */ action) => () => {
    const list = find(selector);
    if (!(list instanceof HTMLSelectElement)) throw new Error(`${selector} is not a drop-down list`);
    list.addEventListener("change", () => action(list.selectedIndex)());
  };
