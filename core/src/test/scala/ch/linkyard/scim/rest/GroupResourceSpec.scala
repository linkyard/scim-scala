package ch.linkyard.scim.rest

import cats.Id
import ch.linkyard.scim.model.Filter
import ch.linkyard.scim.model.Group
import ch.linkyard.scim.model.Group.Member
import ch.linkyard.scim.model.Jsons
import ch.linkyard.scim.rest.TestHelpers.*
import ch.linkyard.scim.spi.Paging
import ch.linkyard.scim.spi.SearchResult
import ch.linkyard.scim.spi.Sorting
import io.circe.parser.parse
import org.scalatest.OptionValues
import org.scalatest.compatible.Assertion
import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers

import java.net.URI
import scala.annotation.unused

class GroupResourceSpec extends AnyFunSpec with Matchers with OptionValues {
  private def withResource[A](@unused _unused: Boolean)(f: (GroupResource[Id], MockStore[Group]) => A): A = {
    implicit val store: MockStore.MockGroupStore = new MockStore.MockGroupStore {}
    val resource = new GroupResource[Id](UrlConfig("https://host.local"))
    f(resource, store)
  }
  private def withResourceOptimized[A](optimizable: Boolean)(f: (GroupResource[Id], MockStore[Group]) => A): A = {
    implicit val store: MockStore.MockOptimizedGroupStore = new MockStore.MockOptimizedGroupStore {}
    val resource = new GroupResource[Id](UrlConfig("https://host.local"))
    val result = f(resource, store)
    store.wasOptimized should be(optimizable)
    result
  }

  describe("Group Resource") {
    val base = URI.create("https://host.local")

    val group1 = Group(Group.Root(
      id = Some("g1"),
      displayName = "Group 1",
      members = Some(Seq(Member("u-1"))),
      meta = Some(Group.groupMeta("g-a").resolveLocation(base)),
    ))
    val group1b = Group(Group.Root(
      id = Some("g1"),
      displayName = "Group 1",
      members = Some(
        Seq(Member("u-1"), Member("u-2"), Member("u-3"))
      ),
      meta = Some(Group.groupMeta("g-a").resolveLocation(base)),
    ))
    val group2 = Group(Jsons.group2)

    def tests(withIt: Boolean => ((GroupResource[Id], MockStore[Group]) => Assertion) => Assertion): Unit = {
      it("should update if patched with single adds on member")(withIt(true) { (rest, store) =>
        store.content = Seq(group1, group2)
        val r = rest.patch(
          Seq("g1"),
          Map.empty,
          body = parse(
            """
              |{
              |  "schemas": ["urn:ietf:params:scim:api:messages:2.0:PatchOp"],
              |  "Operations": [{
              |      "op": "add",
              |      "value": [
              |        { "value": "u-2", "display": "User 2" }
              |      ],
              |      "path": "members"
              |    }]
              |}
              |""".stripMargin
          ).value,
        )
        if r.status == 200 then {
          r.status should be(200)
          Group(r.body.value).id.value should be("g1")
          Group(r.body.value).rootOrDefault.copy(meta = None) should be(Group.Root(
            id = Some("g1"),
            displayName = "Group 1",
            members = Some(Seq(Member("u-1"), Member("u-2", display = Some("User 2")))),
          ))
        } else {
          r.status should be(204)
          r.body should be(None)
        }

        store.content should have size 2
        val members = store.content.find(_.id.contains("g1")).value.rootOrDefault.members.value
        members should have size 2
        members.exists(_.value == "u-1") should be(true)
        members.exists(_.value == "u-2") should be(true)
      })

      it("should update if patched with multiple adds on member")(withIt(true) { (rest, store) =>
        store.content = Seq(group1, group2)
        val r = rest.patch(
          Seq("g1"),
          Map.empty,
          body = parse(
            """
              |{
              |  "schemas": ["urn:ietf:params:scim:api:messages:2.0:PatchOp"],
              |  "Operations": [{
              |      "op": "add",
              |      "value": [
              |        { "value": "u-2", "display": "User 2" },
              |        { "value": "u-3", "display": "User 3" },
              |        { "value": "u-4", "display": "User 4" }
              |      ],
              |      "path": "members"
              |    }]
              |}
              |""".stripMargin
          ).value,
        )
        if r.status == 200 then {
          r.status should be(200)
          Group(r.body.value).id.value should be("g1")
          Group(r.body.value).rootOrDefault.copy(meta = None) should be(Group.Root(
            id = Some("g1"),
            displayName = "Group 1",
            members = Some(Seq(
              Member("u-1"),
              Member("u-2", display = Some("User 2")),
              Member("u-3", display = Some("User 3")),
              Member("u-4", display = Some("User 4")),
            )),
          ))
        } else {
          r.status should be(204)
          r.body should be(None)
        }

        store.content should have size 2
        val members = store.content.find(_.id.contains("g1")).value.rootOrDefault.members.value
        members should have size 4
        members.exists(_.value == "u-1") should be(true)
        members.exists(_.value == "u-2") should be(true)
        members.exists(_.value == "u-3") should be(true)
        members.exists(_.value == "u-4") should be(true)
      })

      it("should update if patched with single remove on member")(withIt(true) { (rest, store) =>
        store.content = Seq(group1b, group2)
        val r = rest.patch(
          Seq("g1"),
          Map.empty,
          body = parse(
            """
              |{
              |  "schemas": ["urn:ietf:params:scim:api:messages:2.0:PatchOp"],
              |  "Operations": [{
              |      "op": "remove",
              |      "path": "members[value eq \"u-1\"]"
              |    }]
              |}
              |""".stripMargin
          ).value,
        )
        if r.status == 200 then {
          r.status should be(200)
          Group(r.body.value).id.value should be("g1")
          Group(r.body.value).rootOrDefault.copy(meta = None) should be(Group.Root(
            id = Some("g1"),
            displayName = "Group 1",
            members = Some(Seq(Member("u-2"), Member("u-3"))),
          ))
        } else {
          r.status should be(204)
          r.body should be(None)
        }

        store.content should have size 2
        val members = store.content.find(_.id.contains("g1")).value.rootOrDefault.members.value
        members should have size 2
        members.exists(_.value == "u-2") should be(true)
        members.exists(_.value == "u-3") should be(true)
      })

      it("should update if patched with single remove on member (alternative/weird way)")(withIt(true) {
        (rest, store) =>
          store.content = Seq(group1b, group2)
          val r = rest.patch(
            Seq("g1"),
            Map.empty,
            body = parse(
              """
              |{
              |  "schemas": ["urn:ietf:params:scim:api:messages:2.0:PatchOp"],
              |  "Operations": [{
              |      "op": "remove",
              |      "path": "members",
              |      "value": [{"value": "u-1"}]
              |    }]
              |}
              |""".stripMargin
            ).value,
          )
          if r.status == 200 then {
            r.status should be(200)
            Group(r.body.value).id.value should be("g1")
            Group(r.body.value).rootOrDefault.copy(meta = None) should be(Group.Root(
              id = Some("g1"),
              displayName = "Group 1",
              members = Some(Seq(Member("u-2"), Member("u-3"))),
            ))
          } else {
            r.status should be(204)
            r.body should be(None)
          }

          store.content should have size 2
          val members = store.content.find(_.id.contains("g1")).value.rootOrDefault.members.value
          members should have size 2
          members.exists(_.value == "u-2") should be(true)
          members.exists(_.value == "u-3") should be(true)
      })

      it("should use update if patched with multiple remove on member")(withIt(false) { (rest, store) =>
        store.content = Seq(group1b, group2)
        val r = rest.patch(
          Seq("g1"),
          Map.empty,
          body = parse(
            """
              |{
              |  "schemas": ["urn:ietf:params:scim:api:messages:2.0:PatchOp"],
              |  "Operations": [{
              |      "op": "remove",
              |      "path": "members[value ne \"u-1\"]"
              |    }]
              |}
              |""".stripMargin
          ).value,
        )
        if r.status == 200 then {
          r.status should be(200)
          Group(r.body.value).id.value should be("g1")
          Group(r.body.value).rootOrDefault.copy(meta = None) should be(Group.Root(
            id = Some("g1"),
            displayName = "Group 1",
            members = Some(Seq(Member("u-1"))),
          ))
        } else {
          r.status should be(204)
          r.body should be(None)
        }

        store.content should have size 2
        val members = store.content.find(_.id.contains("g1")).value.rootOrDefault.members.value
        members should have size 1
        members.head.value should be("u-1")
      })
    }

    describe("unoptimized add/remove Member") {
      tests(withResource)
    }

    describe("optimized add/remove Member") {
      tests(withResourceOptimized)
    }

    describe("includeMembers") {
      it("should pass includeMembers=false on GET and list when excludedAttributes=members") {
        var getFlag: Option[Boolean] = None
        var searchFlag: Option[Boolean] = None
        implicit val store: MockStore.MockGroupStore = new MockStore.MockGroupStore {
          override def get(id: String, includeMembers: Boolean) = {
            getFlag = Some(includeMembers)
            get(id)
          }
          override def search(
            filter: Filter,
            paging: Paging,
            sorting: Option[Sorting],
            includeMembers: Boolean,
          ): SearchResult[Group] = {
            searchFlag = Some(includeMembers)
            search(filter, paging, sorting)
          }
        }
        store.content = Seq(group1)
        val rest = new GroupResource[Id](UrlConfig("https://host.local"))
        rest.get(Seq("g1"), Map("excludedAttributes" -> "members")).status should be(200)
        getFlag.value should be(false)
        rest.get(Seq.empty, Map("excludedAttributes" -> "members")).status should be(200)
        searchFlag.value should be(false)
      }

      it("should pass includeMembers=true when members are not excluded") {
        var getFlag: Option[Boolean] = None
        implicit val store: MockStore.MockGroupStore = new MockStore.MockGroupStore {
          override def get(id: String, includeMembers: Boolean) = {
            getFlag = Some(includeMembers)
            get(id)
          }
        }
        store.content = Seq(group1)
        val rest = new GroupResource[Id](UrlConfig("https://host.local"))
        rest.get(Seq("g1"), Map.empty).status should be(200)
        getFlag.value should be(true)
      }
    }
  }

}
