// The sidebar's ONE name popup: a text box and a button under the control
// that opened it, which asks for a name and sends it. A subsection's create
// and rename, a workspace's rename and a new project all open it, so every
// name the sidebar asks for is asked the same way. A popup may also ask one
// choice beside the name (a new project's personal or work), drawn as radio
// buttons on a row of their own under the text box and the button, and offer
// one action instead of naming (a new project's "Add existing"), drawn as a
// button on the last row.

import { createControl } from "../control.js";
import { windowOf } from "../dom.js";
import { createLogger } from "../log.js";
import type { SidebarContext } from "./context.js";

const log = createLogger("webapp.sidebar.name-popup");

/** The class of the popup that asks for a name. */
export const NAME_POPUP_CLASS = "sb-subsection-popup";

/** One option of a popup's choice. */
export interface NamePopupOption {
  /** What the send is handed when this option is chosen. */
  value: string;
  /** What the option is labelled. */
  label: string;
}

/** A choice a name popup asks beside the name. */
export interface NamePopupChoice {
  /** The options, drawn in order. */
  options: readonly NamePopupOption[];
  /** The value of the option chosen when the popup opens. */
  value: string;
}

/** An action a popup offers INSTEAD of naming, which needs no name. */
export interface NamePopupAction {
  /** Names the action's button's data attribute, `data-<subject>-<key>`. */
  key: string;
  /** What the action's button is labelled. */
  label: string;
  /**
   * Take the action, with CONTROL the element a refusal is drawn beside.
   * Answers whether the daemon took it; a refusal keeps the popup open.
   */
  run: (control: HTMLElement) => Promise<boolean>;
}

/** What a name popup asks for and how it sends it. */
export interface NamePopupSpec {
  /**
   * What is being named, as one word: it names the popup's data attributes
   * (`data-<subject>-popup`, `-name`, `-submit`) and its log records
   * (`sidebar.<subject>.name`, `sidebar.<subject>.popup-open`,
   * `sidebar.<subject>.popup-close`).
   */
  subject: string;
  placeholder: string;
  value: string;
  submitLabel: string;
  /** A choice asked beside the name; a popup without one asks the name alone. */
  choice?: NamePopupChoice;
  /** An action offered instead of naming; a popup without one offers none. */
  action?: NamePopupAction;
  /**
   * Send NAME, with CONTROL the element a refusal is drawn beside, and CHOICE
   * the chosen option's value when the popup asks a choice. Answers whether
   * the daemon took it; a refusal keeps the popup open.
   */
  send: (name: string, control: HTMLElement, choice?: string) => Promise<boolean>;
}

/**
 * Open the name popup under ANCHOR, replacing any open one.
 *
 * Enter in the text box or on a choice's option, or the button, sends;
 * Escape there, or a press anywhere outside it, closes it.
 * It is one of the rail's dropdowns (`dropdowns.ts`), so opening another
 * dropdown closes it, and so does the rail losing the user (`transients.ts`:
 * the page losing focus, as a click into Emacs outside the page does, which
 * the page never sees as a press). A blank name is not sent: the contract
 * refuses one, so the popup keeps waiting rather than provoking the refusal.
 */
export function openNamePopup(sc: SidebarContext, anchor: HTMLElement, spec: NamePopupSpec): HTMLElement {
  const subject = spec.subject;
  const popup = document.createElement("div");
  popup.className = NAME_POPUP_CLASS;
  popup.setAttribute(`data-${subject}-popup`, "");
  const box = anchor.getBoundingClientRect();
  popup.style.top = `${box.bottom + 4}px`;
  popup.style.left = `${Math.max(4, box.right - 220)}px`;

  const input = document.createElement("input");
  input.type = "text";
  input.className = "sb-subsection-name";
  input.setAttribute(`data-${subject}-name`, "");
  input.placeholder = spec.placeholder;
  input.value = spec.value;
  const submit = createControl();
  submit.className = "sb-form-go";
  submit.setAttribute(`data-${subject}-submit`, "");
  submit.textContent = spec.submitLabel;
  const choice = spec.choice === undefined ? null : drawChoice(subject, spec.choice);
  popup.append(input, submit);
  if (choice !== null) popup.appendChild(choice.element);
  const action = spec.action === undefined ? null : drawAction(subject, spec.action);
  if (action !== null) popup.appendChild(action.row);

  const win = windowOf(anchor);
  const outside = (event: PointerEvent): void => {
    if (!popup.contains(event.target as Node)) close("a press outside it");
  };
  const close = (why: string): void => {
    log.debug("closing the {subject} name popup", { operation: `sidebar.${subject}.popup-close`, context: { why } }, { subject });
    popup.remove();
    win.document.removeEventListener("pointerdown", outside, true);
    sc.dropdowns.released(popup);
  };
  const send = (): void => {
    const name = input.value.trim();
    if (name === "") return;
    log.info("naming a sidebar {subject}", { operation: `sidebar.${subject}.name`, context: { length: name.length } }, { subject });
    void spec.send(name, submit, choice?.chosen()).then((ok) => {
      if (ok) close("the name was sent");
    });
  };
  submit.addEventListener("click", (event) => {
    event.preventDefault();
    send();
  });
  // THE CHOICE TAKES THE TEXT BOX'S KEYS, so Enter sends from a focused
  // option as it does from the name, and Escape closes from either.
  const keys = (event: KeyboardEvent): void => {
    if (event.key === "Enter") {
      event.preventDefault();
      send();
    }
    if (event.key === "Escape") close("Escape");
  };
  input.addEventListener("keydown", keys);
  choice?.element.addEventListener("keydown", keys);
  if (action !== null && spec.action !== undefined) {
    const taken = spec.action;
    action.button.addEventListener("click", (event) => {
      event.preventDefault();
      log.info("taking a sidebar {subject} popup's {action}", { operation: `sidebar.${subject}.action` }, { subject, action: taken.key });
      void taken.run(action.button).then((ok) => {
        if (ok) close("the action was taken");
      });
    });
    // Enter on the focused button clicks it; Escape closes from it as from
    // the name.
    action.button.addEventListener("keydown", (event) => {
      if (event.key === "Escape") close("Escape");
    });
  }
  win.document.addEventListener("pointerdown", outside, true);
  // Registered before it is drawn, so the popup it replaces is closed (and
  // stops listening) first.
  sc.dropdowns.opened({ kind: "subsection-popup", element: popup, openers: [anchor], close });
  log.debug("opening the {subject} name popup", {
    operation: `sidebar.${subject}.popup-open`,
    context: { submit: spec.submitLabel },
  }, { subject });
  sc.arrange.layer.appendChild(popup);
  input.focus();
  return popup;
}

/** The class of a popup's choice. */
export const NAME_POPUP_CHOICE_CLASS = "sb-popup-choice";

/**
 * A popup's CHOICE as radio buttons, one per option, the opening value
 * checked: the element, and the value chosen now.
 */
function drawChoice(subject: string, choice: NamePopupChoice): { element: HTMLElement; chosen: () => string } {
  if (!choice.options.some((option) => option.value === choice.value)) {
    throw new Error(`invariant: the ${subject} popup opens on ${choice.value}, which none of its options is`);
  }
  const element = document.createElement("div");
  element.className = NAME_POPUP_CHOICE_CLASS;
  element.setAttribute("role", "radiogroup");
  element.setAttribute(`data-${subject}-choice`, "");
  const radios = choice.options.map((option) => {
    const label = document.createElement("label");
    const radio = document.createElement("input");
    radio.type = "radio";
    radio.name = `sb-${subject}-choice`;
    radio.value = option.value;
    radio.checked = option.value === choice.value;
    radio.setAttribute(`data-${subject}-option`, option.value);
    label.append(radio, option.label);
    element.appendChild(label);
    return radio;
  });
  const chosen = (): string => {
    const checked = radios.find((radio) => radio.checked);
    if (checked === undefined) throw new Error(`invariant: the ${subject} popup's choice has no option checked`);
    return checked.value;
  };
  return { element, chosen };
}

/** The class of a popup's action row. */
export const NAME_POPUP_ACTION_CLASS = "sb-popup-action";

/** A popup's ACTION as a row holding its button: the row, and the button. */
function drawAction(subject: string, action: NamePopupAction): { row: HTMLElement; button: HTMLElement } {
  const row = document.createElement("div");
  row.className = NAME_POPUP_ACTION_CLASS;
  const or = document.createElement("span");
  or.textContent = "or";
  const button = createControl();
  button.className = "sb-form-go";
  button.setAttribute(`data-${subject}-${action.key}`, "");
  button.textContent = action.label;
  row.append(or, button);
  return { row, button };
}
