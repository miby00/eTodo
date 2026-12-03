// Thin DOM bindings for etodo_task_split.gleam; the behaviour lives in Gleam.
import { Ok, Error, toList } from "./gleam.mjs";

const maybe = (value) => (value ? new Ok(value) : new Error(undefined));

export const getElementById = (id) => maybe(document.getElementById(id));

export const querySelector = (root, selector) =>
  maybe(root.querySelector(selector));

export const querySelectorAll = (root, selector) =>
  toList(Array.from(root.querySelectorAll(selector)));

export const closest = (element, selector) =>
  maybe(element instanceof Element && element.closest(selector));

export const getAttribute = (element, name) => {
  const value = element.getAttribute(name);
  return value === null ? new Error(undefined) : new Ok(value);
};

export const setAttribute = (element, name, value) => {
  element.setAttribute(name, value);
};

export const removeAttribute = (element, name) => {
  element.removeAttribute(name);
};

export const matches = (element, selector) =>
  element instanceof Element && element.matches(selector);

export const focus = (element) => {
  element.focus({ preventScroll: true });
  element.scrollIntoView({ block: "nearest" });
};

export const isHidden = (element) => element.hidden;

export const setHidden = (element, hidden) => {
  element.hidden = hidden;
};

export const addClass = (element, name) => {
  element.classList.add(name);
};

export const removeClass = (element, name) => {
  element.classList.remove(name);
};

export const appendChild = (parent, child) => {
  parent.appendChild(child);
};

export const remove = (element) => {
  element.remove();
};

export const textContent = (element) => element.textContent;

export const addEventListener = (target, type, handler) => {
  target.addEventListener(type, handler);
};

export const onDocument = (type, handler) => {
  document.addEventListener(type, handler);
};

export const eventTarget = (event) => event.target;

export const eventKey = (event) => event.key ?? "";

export const eventDetail = (event) => String(event.detail ?? "");

export const preventDefault = (event) => {
  event.preventDefault();
};

export const mediaMatches = (query) => window.matchMedia(query).matches;

export const onMediaChange = (query, handler) => {
  window.matchMedia(query).addEventListener("change", () => handler());
};

export const observeChildren = (element, handler) => {
  new MutationObserver(() => handler()).observe(element, { childList: true });
};

export const locationHash = () => window.location.hash;

export const replaceHash = (hash) => {
  history.replaceState(null, "", hash);
};

export const clearHash = () => {
  history.replaceState(null, "", window.location.pathname + window.location.search);
};
