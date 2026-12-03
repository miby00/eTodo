//// Wide-screen split view for the task page. The server renders each task's
//// details inside its card. On wide screens the selected task's details are
//// moved into the pane beside the list; on narrow screens they go back.
//// The selection itself is kept in the DOM as the `etodo-selected` class.

import gleam/bool
import gleam/list
import gleam/result
import gleam/string

const wide_query = "(min-width: 1200px)"

const task_hash_prefix = "#task-"

const row_selector = ".etodo-row[role=\"group\"]"

pub type Element

pub type Event

type SplitView {
  SplitView(items: Element, pane: Element)
}

pub fn main() -> Nil {
  case get_element_by_id("todo-items"), get_element_by_id("task-detail-pane") {
    Ok(items), Ok(pane) -> start(SplitView(items:, pane:))
    _, _ -> Nil
  }
}

fn start(view: SplitView) -> Nil {
  add_event_listener(view.items, "click", fn(event) { on_click(view, event) })
  add_event_listener(view.items, "keydown", fn(event) { on_key(view, event) })
  add_event_listener(view.items, "focusin", fn(event) { on_focus(view, event) })
  case get_element_by_id("todo-filter") {
    Ok(filter) -> add_event_listener(filter, "input", fn(_) { on_filter(view) })
    Error(_) -> Nil
  }
  on_document("etodo-task-removed", fn(event) {
    on_removed(view, event_detail(event))
  })
  on_media_change(wide_query, fn() { sync_layout(view) })
  observe_children(view.items, fn() { update_rows(view) })
  sync_layout(view)
}

// Event handlers

fn on_click(view: SplitView, event: Event) -> Nil {
  let target = event_target(event)
  case is_wide(), closest(target, ".etodo-row"), is_control(target) {
    True, Ok(row), False -> select_row(view, row)
    _, _, _ -> Nil
  }
}

/// Enter or Space selects the focused row; the arrow keys, Home and End move
/// to another visible task, and the selection follows the focus.
fn on_key(view: SplitView, event: Event) -> Nil {
  let target = event_target(event)
  use <- bool.guard(!is_wide() || !matches(target, row_selector), Nil)
  let card = closest(target, "li[data-uid]")
  case event_key(event), card {
    "Enter", Ok(card) | " ", Ok(card) -> {
      prevent_default(event)
      select(view, card, True)
    }
    "ArrowDown", Ok(card) -> move_to(view, event, next_visible(view, card))
    "ArrowUp", Ok(card) -> move_to(view, event, previous_visible(view, card))
    "Home", _ -> move_to(view, event, first_visible(view))
    "End", _ -> move_to(view, event, list.last(visible_cards(view)))
    _, _ -> Nil
  }
}

fn on_focus(view: SplitView, event: Event) -> Nil {
  let target = event_target(event)
  case is_wide() && matches(target, row_selector) {
    True -> select_row(view, target)
    False -> Nil
  }
}

fn move_to(view: SplitView, event: Event, card: Result(Element, Nil)) -> Nil {
  prevent_default(event)
  case card {
    Ok(card) -> {
      select(view, card, True)
      with_child(card, ".etodo-row", focus)
    }
    Error(_) -> Nil
  }
}

fn on_filter(view: SplitView) -> Nil {
  drop_hidden_selection(view)
  case is_wide(), selected(view) {
    True, Error(_) -> select_first_visible(view)
    _, _ -> Nil
  }
}

fn on_removed(view: SplitView, removed_uid: String) -> Nil {
  case location_hash() == task_hash_prefix <> removed_uid {
    True -> clear_hash()
    False -> Nil
  }
  // The removed card is gone, so its details may be left in the pane.
  case selected(view) {
    Ok(_) -> Nil
    Error(_) -> {
      return_details(view)
      case is_wide() {
        True -> select_first_visible(view)
        False -> Nil
      }
    }
  }
}

// Layout

fn sync_layout(view: SplitView) -> Nil {
  case is_wide() {
    True -> {
      drop_hidden_selection(view)
      let requested = case location_hash() {
        "#task-" <> uid -> uid
        _ -> ""
      }
      case
        list.find(visible_cards(view), fn(card) { uid(card) == requested })
        |> result.lazy_or(fn() { first_visible(view) })
      {
        Ok(card) -> select(view, card, False)
        Error(_) -> Nil
      }
    }
    False -> return_details(view)
  }
  update_rows(view)
}

fn select_row(view: SplitView, row: Element) -> Nil {
  case closest(row, "li[data-uid]") {
    Ok(card) -> select(view, card, True)
    Error(_) -> Nil
  }
}

fn select_first_visible(view: SplitView) -> Nil {
  case first_visible(view) {
    Ok(card) -> select(view, card, False)
    Error(_) -> Nil
  }
}

/// Shows the card's details in the pane. `remember` puts the task in the URL,
/// which is only done when the user picks a task.
fn select(view: SplitView, card: Element, remember: Bool) -> Nil {
  use <- bool.guard(!is_wide() || is_hidden(card), Nil)
  let already_selected = result.map(selected(view), uid) == Ok(uid(card))
  case already_selected, query_selector(card, ".etodo-details") {
    False, Ok(details) -> {
      return_details(view)
      add_class(card, "etodo-selected")
      append_child(view.pane, details)
      set_placeholder_hidden(view, True)
    }
    _, _ -> Nil
  }
  update_rows(view)
  let hash = task_hash_prefix <> uid(card)
  case remember && location_hash() != hash {
    True -> replace_hash(hash)
    False -> Nil
  }
}

/// Moves any details in the pane back to their card and clears the selection.
fn return_details(view: SplitView) -> Nil {
  query_selector_all(view.pane, ":scope > .etodo-details")
  |> list.each(fn(details) {
    let owner =
      get_attribute(details, "data-task-details")
      |> result.try(fn(uid) { get_element_by_id("task-" <> uid) })
    case owner {
      Ok(card) -> append_child(card, details)
      Error(_) -> remove(details)
    }
  })
  query_selector_all(view.items, ":scope > li.etodo-selected")
  |> list.each(remove_class(_, "etodo-selected"))
  set_placeholder_hidden(view, False)
}

fn drop_hidden_selection(view: SplitView) -> Nil {
  case selected(view) {
    Ok(card) ->
      case is_hidden(card) {
        True -> return_details(view)
        False -> Nil
      }
    Error(_) -> Nil
  }
}

/// Wide rows act as selectable groups; narrow rows are left as rendered.
fn update_rows(view: SplitView) -> Nil {
  let wide = is_wide()
  let selected_uid = result.map(selected(view), uid)
  use card <- list.each(cards(view))
  use row <- with_child(card, ".etodo-row")
  case wide {
    True -> {
      let title =
        query_selector(row, ".etodo-title")
        |> result.map(text_content)
        |> result.unwrap("")
        |> string.trim
      set_attribute(row, "role", "group")
      set_attribute(row, "tabindex", "0")
      set_attribute(
        row,
        "aria-label",
        "View details for "
          <> title
          <> ". Use the up and down arrows to change task.",
      )
      set_attribute(
        row,
        "aria-keyshortcuts",
        "Enter Space ArrowUp ArrowDown Home End",
      )
      set_attribute(row, "aria-pressed", case selected_uid == Ok(uid(card)) {
        True -> "true"
        False -> "false"
      })
    }
    False ->
      ["role", "tabindex", "aria-label", "aria-keyshortcuts", "aria-pressed"]
      |> list.each(remove_attribute(row, _))
  }
}

fn set_placeholder_hidden(view: SplitView, hidden: Bool) -> Nil {
  use placeholder <- with_child(view.pane, ".etodo-detail-empty")
  set_hidden(placeholder, hidden)
}

// Queries

fn is_wide() -> Bool {
  media_matches(wide_query)
}

fn is_control(element: Element) -> Bool {
  closest(element, "a, button, input, label, select, textarea, form")
  |> result.is_ok
}

fn cards(view: SplitView) -> List(Element) {
  query_selector_all(view.items, ":scope > li[data-uid]")
}

fn visible_cards(view: SplitView) -> List(Element) {
  list.filter(cards(view), fn(card) { !is_hidden(card) })
}

fn first_visible(view: SplitView) -> Result(Element, Nil) {
  list.first(visible_cards(view))
}

fn next_visible(view: SplitView, card: Element) -> Result(Element, Nil) {
  let current = uid(card)
  visible_cards(view)
  |> list.drop_while(fn(other) { uid(other) != current })
  |> list.drop(1)
  |> list.first
}

fn previous_visible(view: SplitView, card: Element) -> Result(Element, Nil) {
  let current = uid(card)
  visible_cards(view)
  |> list.take_while(fn(other) { uid(other) != current })
  |> list.last
}

fn selected(view: SplitView) -> Result(Element, Nil) {
  query_selector(view.items, ":scope > li.etodo-selected")
}

fn uid(card: Element) -> String {
  get_attribute(card, "data-uid") |> result.unwrap("")
}

fn with_child(
  parent: Element,
  selector: String,
  apply: fn(Element) -> Nil,
) -> Nil {
  case query_selector(parent, selector) {
    Ok(child) -> apply(child)
    Error(_) -> Nil
  }
}

// DOM bindings

@external(javascript, "./etodo_task_split.ffi.mjs", "getElementById")
fn get_element_by_id(id: String) -> Result(Element, Nil)

@external(javascript, "./etodo_task_split.ffi.mjs", "querySelector")
fn query_selector(root: Element, selector: String) -> Result(Element, Nil)

@external(javascript, "./etodo_task_split.ffi.mjs", "querySelectorAll")
fn query_selector_all(root: Element, selector: String) -> List(Element)

@external(javascript, "./etodo_task_split.ffi.mjs", "closest")
fn closest(element: Element, selector: String) -> Result(Element, Nil)

@external(javascript, "./etodo_task_split.ffi.mjs", "getAttribute")
fn get_attribute(element: Element, name: String) -> Result(String, Nil)

@external(javascript, "./etodo_task_split.ffi.mjs", "setAttribute")
fn set_attribute(element: Element, name: String, value: String) -> Nil

@external(javascript, "./etodo_task_split.ffi.mjs", "removeAttribute")
fn remove_attribute(element: Element, name: String) -> Nil

@external(javascript, "./etodo_task_split.ffi.mjs", "matches")
fn matches(element: Element, selector: String) -> Bool

@external(javascript, "./etodo_task_split.ffi.mjs", "focus")
fn focus(element: Element) -> Nil

@external(javascript, "./etodo_task_split.ffi.mjs", "isHidden")
fn is_hidden(element: Element) -> Bool

@external(javascript, "./etodo_task_split.ffi.mjs", "setHidden")
fn set_hidden(element: Element, hidden: Bool) -> Nil

@external(javascript, "./etodo_task_split.ffi.mjs", "addClass")
fn add_class(element: Element, name: String) -> Nil

@external(javascript, "./etodo_task_split.ffi.mjs", "removeClass")
fn remove_class(element: Element, name: String) -> Nil

@external(javascript, "./etodo_task_split.ffi.mjs", "appendChild")
fn append_child(parent: Element, child: Element) -> Nil

@external(javascript, "./etodo_task_split.ffi.mjs", "remove")
fn remove(element: Element) -> Nil

@external(javascript, "./etodo_task_split.ffi.mjs", "textContent")
fn text_content(element: Element) -> String

@external(javascript, "./etodo_task_split.ffi.mjs", "addEventListener")
fn add_event_listener(
  target: Element,
  type_: String,
  handler: fn(Event) -> Nil,
) -> Nil

@external(javascript, "./etodo_task_split.ffi.mjs", "onDocument")
fn on_document(type_: String, handler: fn(Event) -> Nil) -> Nil

@external(javascript, "./etodo_task_split.ffi.mjs", "eventTarget")
fn event_target(event: Event) -> Element

@external(javascript, "./etodo_task_split.ffi.mjs", "eventKey")
fn event_key(event: Event) -> String

@external(javascript, "./etodo_task_split.ffi.mjs", "eventDetail")
fn event_detail(event: Event) -> String

@external(javascript, "./etodo_task_split.ffi.mjs", "preventDefault")
fn prevent_default(event: Event) -> Nil

@external(javascript, "./etodo_task_split.ffi.mjs", "mediaMatches")
fn media_matches(query: String) -> Bool

@external(javascript, "./etodo_task_split.ffi.mjs", "onMediaChange")
fn on_media_change(query: String, handler: fn() -> Nil) -> Nil

@external(javascript, "./etodo_task_split.ffi.mjs", "observeChildren")
fn observe_children(element: Element, handler: fn() -> Nil) -> Nil

@external(javascript, "./etodo_task_split.ffi.mjs", "locationHash")
fn location_hash() -> String

@external(javascript, "./etodo_task_split.ffi.mjs", "replaceHash")
fn replace_hash(hash: String) -> Nil

@external(javascript, "./etodo_task_split.ffi.mjs", "clearHash")
fn clear_hash() -> Nil
