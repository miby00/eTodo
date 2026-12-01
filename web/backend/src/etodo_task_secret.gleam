import gleam/list
import gleam/string
import lustre/attribute
import lustre/element
import lustre/element/html

const uppercase = "ABCDEFGHJKLMNPQRSTUVWXYZ"

const lowercase = "abcdefghijkmnpqrstuvwxyz"

const digits = "23456789"

const symbols = "!@#$%&*-"

@external(erlang, "crypto", "strong_rand_bytes")
fn strong_random_bytes(size: Int) -> BitArray

pub fn generate_password() -> String {
  // 64 characters divide the byte range exactly, so no character is favoured.
  let alphabet =
    string.to_graphemes(uppercase <> lowercase <> digits <> symbols)
  let password = sample_password(strong_random_bytes(15), alphabet, [])
  case
    list.all([uppercase, lowercase, digits, symbols], fn(group) {
      list.any(string.to_graphemes(group), string.contains(password, _))
    })
  {
    True -> password
    False -> generate_password()
  }
}

fn sample_password(
  bytes: BitArray,
  alphabet: List(String),
  chars: List(String),
) -> String {
  case bytes {
    <<byte, rest:bits>> -> {
      let assert [char, ..] = list.drop(alphabet, byte % 64)
      sample_password(rest, alphabet, [char, ..chars])
    }
    <<>> -> chars |> list.reverse |> string.concat
    _ -> panic as "Expected whole random bytes"
  }
}

pub fn password_field(value: String) -> String {
  html.div([attribute.class("input-group")], [
    html.input([
      attribute.class("form-control"),
      attribute.id("task-secret"),
      attribute.type_("password"),
      attribute.name("secret"),
      attribute.attribute("autocomplete", "off"),
      attribute.attribute("maxlength", "4096"),
      attribute.value(value),
    ]),
    html.button(
      [
        attribute.type_("submit"),
        attribute.class("btn btn-outline-secondary"),
        attribute.attribute("form", "task-secret-generator"),
        attribute.attribute("aria-label", "Generate password"),
        attribute.title("Generate password"),
      ],
      [html.text("\u{2699}")],
    ),
  ])
  |> element.to_string
}
