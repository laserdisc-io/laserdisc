# JSON with circe

`laserdisc-circe` stores values as JSON, with
[circe](https://circe.github.io/circe/).

```scala
libraryDependencies += "io.laserdisc" %% "laserdisc-circe" % "@VERSION@"
```

In a Scala.js or Scala Native project, use `%%%` instead of `%%`.

Import `laserdisc.interop.circe.*`. Then store a circe `Json`, and read it back
as one:

```scala mdoc:compile-only
import io.circe.{Decoder, Encoder, Json}
import io.circe.syntax.*

import laserdisc.*
import laserdisc.redis_8_10.*
import laserdisc.auto.*
import laserdisc.interop.circe.*

final case class User(name: String, age: Int)

implicit val userEncoder: Encoder[User] = Encoder.forProduct2("name", "age")(u => (u.name, u.age))
implicit val userDecoder: Decoder[User] = Decoder.forProduct2("name", "age")(User.apply)

val save = set("user", User("Ada", 36).asJson)
val load = get[Json]("user")

// once the reply is in, turn the Json back into a User with its Decoder
def user(json: Json): Decoder.Result[User] = json.as[User]
```

To store a type as JSON directly, give it a `Show` and a `Read` made from its
`Encoder` and `Decoder`:

```scala mdoc:compile-only
import io.circe.{Decoder, Encoder}

import laserdisc.*
import laserdisc.redis_8_10.*
import laserdisc.auto.*
import laserdisc.interop.circe.*

final case class User(name: String, age: Int)

implicit val userEncoder: Encoder[User] = Encoder.forProduct2("name", "age")(u => (u.name, u.age))
implicit val userDecoder: Decoder[User] = Decoder.forProduct2("name", "age")(User.apply)

implicit val userShow: Show[User]       = showAsJson[User]
implicit val userRead: Read[Bulk, User] = readAsJson[User]

val save = set("user", User("Ada", 36))
val load = get[User]("user")
```

Only `Json` and the types you choose are stored as JSON: a `String` or an `Int`
is stored as it is. A stored value that isn't valid JSON, or doesn't match the
`Decoder`, gives an error.

On Scala.js, numbers in JSON are `Double`s, so whole numbers above
9007199254740992, or with more digits than a `Double` holds, come back changed.
Store such numbers as JSON strings.
