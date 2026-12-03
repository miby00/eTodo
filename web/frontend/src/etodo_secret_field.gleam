@target(javascript)
import lustre
import lustre/attribute
import lustre/element.{type Element}
import lustre/element/html
import lustre/event

pub fn init(value: String) -> String {
  value
}

pub fn update(_value: String, new_value: String) -> String {
  new_value
}

pub fn view(value: String) -> Element(String) {
  html.div([attribute.class("input-group")], [
    html.input([
      attribute.class("form-control"),
      attribute.id("task-secret"),
      attribute.type_("password"),
      attribute.name("secret"),
      attribute.attribute("autocomplete", "off"),
      attribute.attribute("maxlength", "4096"),
      attribute.value(value),
      event.on_input(fn(value) { value }),
    ]),
    html.button(
      [
        attribute.type_("submit"),
        attribute.class("btn btn-outline-secondary"),
        attribute.attribute("form", "task-secret-generator"),
        attribute.attribute("aria-label", "Generate password"),
        attribute.title("Generate password"),
        attribute.disabled(value != ""),
      ],
      [html.text("\u{2699}")],
    ),
  ])
}

@target(javascript)
@external(javascript, "./etodo_secret_field.ffi.mjs", "initialValue")
fn initial_value() -> String

@target(javascript)
pub fn main() {
  let assert Ok(_) =
    lustre.simple(init, update, view)
    |> lustre.start("#task-secret-field", initial_value())
}
