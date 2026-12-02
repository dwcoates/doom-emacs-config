/**
 * add-control — THE SIDEBAR'S ONE "+": a repository header's new subsection,
 * the Open heading's new project and the Chat app's new thread are each this
 * control, so every "+" the rail draws looks and is styled the same
 * (`#ws-sidebar .sb-add`, grey like an unfolded repository's name).
 */
import { createControl, type Control } from "../control.js";

/** The class every sidebar "+" is drawn with. */
export const ADD_CONTROL_CLASS = "sb-add";

/** What one "+" is for. */
export interface AddControlSpec {
  /** The data attribute naming what the "+" adds, and its value. */
  attribute: readonly [name: string, value: string];
  /** The tooltip saying what the "+" adds. */
  title: string;
  /** What a click does. */
  onClick: () => void;
  /**
   * The click is the control's own: it never reaches the header the "+"
   * sits in, whose own click folds the section. A "+" in a heading that
   * folds nothing leaves the click to bubble.
   */
  ownsClick: boolean;
}

/** One sidebar "+" as SPEC says. */
export function drawAddControl(spec: AddControlSpec): Control {
  const button = createControl();
  button.className = ADD_CONTROL_CLASS;
  button.setAttribute(spec.attribute[0], spec.attribute[1]);
  button.textContent = "+";
  button.title = spec.title;
  button.addEventListener("click", (event) => {
    if (spec.ownsClick) {
      event.preventDefault();
      event.stopPropagation();
    }
    spec.onClick();
  });
  return button;
}
