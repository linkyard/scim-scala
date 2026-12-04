package ch.linkyard.scim.rest

import cats.Id
import ch.linkyard.scim.model.Codecs.given
import ch.linkyard.scim.model.Group
import ch.linkyard.scim.model.ListResponse
import ch.linkyard.scim.model.User
import ch.linkyard.scim.rest.MockStore.MockOptimizedGroupStore
import ch.linkyard.scim.rest.MockStore.MockUserStore
import ch.linkyard.scim.rest.Resource.Path
import ch.linkyard.scim.rest.TestHelpers.*
import io.circe.Json
import io.circe.parser.parse
import org.scalatest.BeforeAndAfterEach
import org.scalatest.OptionValues
import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers

/** Okta outbound SCIM 2.0 client (User-Agent: Okta SCIM Client 1.0.0).
  *
  * Request shapes from https://developer.okta.com/docs/api/openapi/okta-scim/guides/scim-20
  */
class OktaClientSpec extends AnyFunSpec with Matchers with OptionValues with BeforeAndAfterEach {
  private implicit object Users extends MockUserStore
  private implicit object Groups extends MockOptimizedGroupStore

  private val urlRoot = "https://host.local/scim/v2"
  private val api = RestApi[Id](UrlConfig(urlRoot))
  private val root: Path = Seq.empty

  override def beforeEach(): Unit = {
    Users.content = Seq.empty
    Groups.content = Seq.empty
  }

  private def json(s: String): Json = parse(s).value

  private def integersNotStrings(body: Json): Unit = {
    Seq("totalResults", "startIndex", "itemsPerPage").foreach { field =>
      body.hcursor.downField(field).focus.foreach { v =>
        withClue(s"$field must be a JSON number, not a string (Okta SCIM 2.0)") {
          v.isNumber should be(true)
        }
      }
    }
  }

  private def createOktaUser(
    userName: String = "test.user@okta.local",
    givenName: String = "Test",
    familyName: String = "User",
    externalId: Option[String] = Some("00ujl29u0le5T6Aj10h7"),
  ): User = {
    val external = externalId.map(id => s""""externalId": "$id",""").getOrElse("")
    val r = api.user.post(
      root,
      Map.empty,
      body = json(
        s"""{
          |"schemas": ["urn:ietf:params:scim:schemas:core:2.0:User"],
          |"userName": "$userName",
          |"name": {"givenName": "$givenName", "familyName": "$familyName"},
          |"emails": [{"primary": true, "value": "$userName", "type": "work"}],
          |"displayName": "$givenName $familyName",
          |"locale": "en-US",
          |$external
          |"groups": [],
          |"password": "1mz050nq",
          |"active": true
          |}""".stripMargin
      ),
    )
    r.status should be(201)
    r.body.value.as[User].value
  }

  private def createOktaGroup(displayName: String = "Test SCIMv2"): Group = {
    val r = api.group.post(
      root,
      Map.empty,
      body = json(
        s"""{
          |"schemas": ["urn:ietf:params:scim:schemas:core:2.0:Group"],
          |"displayName": "$displayName",
          |"members": []
          |}""".stripMargin
      ),
    )
    r.status should be(201)
    r.body.value.as[Group].value
  }

  describe("Okta SCIM 2.0 client") {
    describe("discovery") {
      it("should accept the provisioning probe GET /Users?startIndex=1&count=2") {
        val r = api.user.get(root, Map("startIndex" -> "1", "count" -> "2"))
        r.status should be(200)
        val body = r.body.value
        integersNotStrings(body)
        val lr = body.as[ListResponse].value
        lr.totalResults should be(0)
        lr.Resources shouldBe empty
      }

      it("should accept the provisioning probe GET /Groups?startIndex=1&count=100") {
        val r = api.group.get(root, Map("startIndex" -> "1", "count" -> "100"))
        r.status should be(200)
        integersNotStrings(r.body.value)
        r.body.value.as[ListResponse].value.totalResults should be(0)
      }

      it("should return ServiceProviderConfig with patch and filter supported") {
        val r = api.serviceProviderConfig.get(root, Map.empty)
        r.status should be(200)
        val c = r.body.value.hcursor
        c.downField("patch").downField("supported").as[Boolean].toOption.value should be(true)
        c.downField("filter").downField("supported").as[Boolean].toOption.value should be(true)
      }
    }

    describe("users") {
      it("should return an empty ListResponse for userName eq filter when missing") {
        val r = api.user.get(
          root,
          Map("filter" -> "userName eq \"test.user@okta.local\"", "startIndex" -> "1", "count" -> "100"),
        )
        r.status should be(200)
        integersNotStrings(r.body.value)
        val lr = r.body.value.as[ListResponse].value
        lr.totalResults should be(0)
        lr.Resources shouldBe empty
      }

      it("should match an existing user by userName eq filter") {
        val created = createOktaUser()
        val r = api.user.get(
          root,
          Map("filter" -> "userName eq \"test.user@okta.local\"", "startIndex" -> "1", "count" -> "100"),
        )
        r.status should be(200)
        val lr = r.body.value.as[ListResponse].value
        lr.totalResults should be(1)
        lr.Resources.head.as[User].value.id.value should be(created.id.value)
      }

      it("should create a user with Okta POST body (password placeholder, empty groups, locale, externalId)") {
        val user = createOktaUser()
        user.id.isDefined should be(true)
        val rootUser = user.rootOrDefault
        rootUser.userName should be("test.user@okta.local")
        rootUser.name.value.givenName.value should be("Test")
        rootUser.name.value.familyName.value should be("User")
        rootUser.displayName.value should be("Test User")
        rootUser.externalId.value should be("00ujl29u0le5T6Aj10h7")
        rootUser.active.value should be(true)
        rootUser.emails.value.head.value.value should be("test.user@okta.local")
        rootUser.emails.value.head.`type`.value should be("work")
        rootUser.emails.value.head.primary.value should be(true)
        rootUser.locale.map(_.toLanguageTag).value should be("en-US")
        Users.content should have size 1
      }

      it("should return 409 uniqueness when creating a duplicate userName") {
        createOktaUser()
        val r = api.user.post(
          root,
          Map.empty,
          body = json(
            """{
              |"schemas": ["urn:ietf:params:scim:schemas:core:2.0:User"],
              |"userName": "test.user@okta.local",
              |"name": {"givenName": "Test", "familyName": "User"},
              |"emails": [{"primary": true, "value": "test.user@okta.local", "type": "work"}],
              |"displayName": "Test User",
              |"locale": "en-US",
              |"groups": [],
              |"password": "1mz050nq",
              |"active": true
              |}""".stripMargin
          ),
        )
        r.status should be(409)
        r.body.value.hcursor.downField("scimType").as[String].toOption.value should be("uniqueness")
      }

      it("should page users with integer startIndex/count/totalResults") {
        (1 to 150).foreach { i =>
          createOktaUser(userName = s"user$i@okta.local", givenName = s"U$i")
        }
        val page1 = api.user.get(root, Map("startIndex" -> "1", "count" -> "100"))
        page1.status should be(200)
        integersNotStrings(page1.body.value)
        val lr1 = page1.body.value.as[ListResponse].value
        lr1.totalResults should be(150)
        lr1.Resources should have size 100

        val page2 = api.user.get(root, Map("startIndex" -> "101", "count" -> "100"))
        page2.status should be(200)
        integersNotStrings(page2.body.value)
        val lr2 = page2.body.value.as[ListResponse].value
        lr2.totalResults should be(150)
        lr2.Resources should have size 50
      }

      it("should GET a specific user by id") {
        val created = createOktaUser()
        val r = api.user.get(Seq(created.id.value), Map.empty)
        r.status should be(200)
        val user = r.body.value.as[User].value
        user.id.value should be(created.id.value)
        user.rootOrDefault.userName should be("test.user@okta.local")
        user.rootOrDefault.active.value should be(true)
      }

      it("should PUT profile updates (OIN / AIW attribute sync)") {
        val created = createOktaUser()
        val id = created.id.value
        val r = api.user.put(
          Seq(id),
          Map.empty,
          body = json(
            s"""{
              |"schemas": ["urn:ietf:params:scim:schemas:core:2.0:User"],
              |"id": "$id",
              |"userName": "test.user@okta.local",
              |"name": {"givenName": "Another", "middleName": "Excited", "familyName": "User"},
              |"emails": [{"primary": true, "value": "test.user@okta.local", "type": "work", "display": "test.user@okta.local"}],
              |"active": true,
              |"groups": []
              |}""".stripMargin
          ),
        )
        r.status should be(200)
        val user = r.body.value.as[User].value.rootOrDefault
        user.name.value.givenName.value should be("Another")
        user.name.value.middleName.value should be("Excited")
        user.name.value.familyName.value should be("User")
        user.active.value should be(true)
      }

      it("should PATCH deactivate with pathless replace of active false (OIN)") {
        val created = createOktaUser()
        val r = api.user.patch(
          Seq(created.id.value),
          Map.empty,
          body = json(
            """{
              |"schemas": ["urn:ietf:params:scim:api:messages:2.0:PatchOp"],
              |"Operations": [{"op": "replace", "value": {"active": false}}]
              |}""".stripMargin
          ),
        )
        r.status should (be(200) or be(204))
        Users.content.head.rootOrDefault.active.value should be(false)
      }

      it("should PATCH activate with pathless replace of active true (OIN)") {
        val created = createOktaUser()
        api.user.patch(
          Seq(created.id.value),
          Map.empty,
          body = json(
            """{"schemas":["urn:ietf:params:scim:api:messages:2.0:PatchOp"],"Operations":[{"op":"replace","value":{"active":false}}]}"""
          ),
        )
        val r = api.user.patch(
          Seq(created.id.value),
          Map.empty,
          body = json(
            """{
              |"schemas": ["urn:ietf:params:scim:api:messages:2.0:PatchOp"],
              |"Operations": [{"op": "replace", "value": {"active": true}}]
              |}""".stripMargin
          ),
        )
        r.status should (be(200) or be(204))
        Users.content.head.rootOrDefault.active.value should be(true)
      }

      it("should PATCH password sync with pathless replace (OIN)") {
        val created = createOktaUser()
        val r = api.user.patch(
          Seq(created.id.value),
          Map.empty,
          body = json(
            """{
              |"schemas": ["urn:ietf:params:scim:api:messages:2.0:PatchOp"],
              |"Operations": [{"op": "replace", "value": {"password": "actualPassword"}}]
              |}""".stripMargin
          ),
        )
        r.status should (be(200) or be(204))
        Users.content.head.rootOrDefault.password.value should be("actualPassword")
      }

      it("should PUT deactivate for AIW custom apps") {
        val created = createOktaUser()
        val id = created.id.value
        val r = api.user.put(
          Seq(id),
          Map.empty,
          body = json(
            s"""{
              |"schemas": ["urn:ietf:params:scim:schemas:core:2.0:User"],
              |"id": "$id",
              |"userName": "test.user@okta.local",
              |"name": {"givenName": "Test", "familyName": "User"},
              |"emails": [{"primary": true, "value": "test.user@okta.local", "type": "work"}],
              |"active": false,
              |"groups": []
              |}""".stripMargin
          ),
        )
        r.status should be(200)
        r.body.value.as[User].value.rootOrDefault.active.value should be(false)
      }
    }

    describe("groups") {
      it("should create a group with empty members") {
        val group = createOktaGroup()
        group.id.isDefined should be(true)
        group.rootOrDefault.displayName should be("Test SCIMv2")
        Groups.content should have size 1
      }

      it("should filter groups by displayName eq") {
        createOktaGroup("Test SCIMv2")
        createOktaGroup("Other")
        val r = api.group.get(
          root,
          Map("filter" -> "displayName eq \"Test SCIMv2\"", "startIndex" -> "1", "count" -> "100"),
        )
        r.status should be(200)
        integersNotStrings(r.body.value)
        val lr = r.body.value.as[ListResponse].value
        lr.totalResults should be(1)
        lr.Resources.head.as[Group].value.rootOrDefault.displayName should be("Test SCIMv2")
      }

      it("should return empty ListResponse when displayName filter matches nothing") {
        createOktaGroup("Other")
        val r = api.group.get(
          root,
          Map("filter" -> "displayName eq \"Test SCIMv2\"", "startIndex" -> "1", "count" -> "100"),
        )
        r.status should be(200)
        r.body.value.as[ListResponse].value.totalResults should be(0)
      }

      it("should GET a group by id including members when no query params") {
        val user = createOktaUser()
        val group = createOktaGroup()
        val gid = group.id.value
        api.group.patch(
          Seq(gid),
          Map.empty,
          body = json(
            s"""{
              |"schemas": ["urn:ietf:params:scim:api:messages:2.0:PatchOp"],
              |"Operations": [{
              |  "op": "add",
              |  "path": "members",
              |  "value": [{"value": "${user.id.value}", "display": "test.user@okta.local"}]
              |}]
              |}""".stripMargin
          ),
        )
        val r = api.group.get(Seq(gid), Map.empty)
        r.status should be(200)
        val members = r.body.value.as[Group].value.rootOrDefault.members.value
        members.map(_.value) should contain(user.id.value)
      }

      it("should PATCH group displayName with pathless replace including id (OIN)") {
        val group = createOktaGroup()
        val gid = group.id.value
        val r = api.group.patch(
          Seq(gid),
          Map.empty,
          body = json(
            s"""{
              |"schemas": ["urn:ietf:params:scim:api:messages:2.0:PatchOp"],
              |"Operations": [{
              |  "op": "replace",
              |  "value": {"id": "$gid", "displayName": "Test SCIMv20"}
              |}]
              |}""".stripMargin
          ),
        )
        r.status should (be(200) or be(204))
        Groups.content.find(_.id.contains(gid)).value.rootOrDefault.displayName should be("Test SCIMv20")
      }

      it("should PUT group name and members (AIW)") {
        val user = createOktaUser()
        val group = createOktaGroup()
        val gid = group.id.value
        val r = api.group.put(
          Seq(gid),
          Map.empty,
          body = json(
            s"""{
              |"schemas": ["urn:ietf:params:scim:schemas:core:2.0:Group"],
              |"displayName": "Tour Guides",
              |"members": [
              |  {"value": "${user.id.value}", "display": "test.user@okta.local"}
              |]
              |}""".stripMargin
          ),
        )
        r.status should be(200)
        val updated = r.body.value.as[Group].value.rootOrDefault
        updated.displayName should be("Tour Guides")
        updated.members.value.map(_.value) should contain(user.id.value)
      }

      it("should PATCH membership with remove-by-filter then add (OIN)") {
        val keep = createOktaUser("keep@okta.local", "Keep")
        val drop = createOktaUser("drop@okta.local", "Drop")
        val add = createOktaUser("add@okta.local", "Add")
        val group = createOktaGroup()
        val gid = group.id.value
        api.group.patch(
          Seq(gid),
          Map.empty,
          body = json(
            s"""{
              |"schemas": ["urn:ietf:params:scim:api:messages:2.0:PatchOp"],
              |"Operations": [{
              |  "op": "add",
              |  "path": "members",
              |  "value": [
              |    {"value": "${keep.id.value}", "display": "keep@okta.local"},
              |    {"value": "${drop.id.value}", "display": "drop@okta.local"}
              |  ]
              |}]
              |}""".stripMargin
          ),
        )

        val r = api.group.patch(
          Seq(gid),
          Map.empty,
          body = json(
            s"""{
              |"schemas": ["urn:ietf:params:scim:api:messages:2.0:PatchOp"],
              |"Operations": [
              |  {"op": "remove", "path": "members[value eq \\"${drop.id.value}\\"]"},
              |  {
              |    "op": "add",
              |    "path": "members",
              |    "value": [{"value": "${add.id.value}", "display": "add@okta.local"}]
              |  }
              |]
              |}""".stripMargin
          ),
        )
        r.status should (be(200) or be(204))
        val members = Groups.content.find(_.id.contains(gid)).value.rootOrDefault.members.getOrElse(Nil).map(_.value)
        members should contain(keep.id.value)
        members should contain(add.id.value)
        members should not contain drop.id.value
      }

      it("should PATCH replace all group members") {
        val a = createOktaUser("a@okta.local", "A")
        val b = createOktaUser("b@okta.local", "B")
        val c = createOktaUser("c@okta.local", "C")
        val group = createOktaGroup()
        val gid = group.id.value
        api.group.patch(
          Seq(gid),
          Map.empty,
          body = json(
            s"""{
              |"schemas": ["urn:ietf:params:scim:api:messages:2.0:PatchOp"],
              |"Operations": [{
              |  "op": "add", "path": "members",
              |  "value": [{"value": "${a.id.value}", "display": "a@okta.local"}]
              |}]
              |}""".stripMargin
          ),
        )

        val r = api.group.patch(
          Seq(gid),
          Map.empty,
          body = json(
            s"""{
              |"schemas": ["urn:ietf:params:scim:api:messages:2.0:PatchOp"],
              |"Operations": [{
              |  "op": "replace",
              |  "path": "members",
              |  "value": [
              |    {"value": "${b.id.value}", "display": "b@okta.local"},
              |    {"value": "${c.id.value}", "display": "c@okta.local"}
              |  ]
              |}]
              |}""".stripMargin
          ),
        )
        r.status should (be(200) or be(204))
        val members = Groups.content.find(_.id.contains(gid)).value.rootOrDefault.members.value.map(_.value)
        members should contain theSameElementsAs Seq(b.id.value, c.id.value)
      }

      it("should DELETE a pushed group with 204") {
        val group = createOktaGroup()
        val r = api.group.delete(Seq(group.id.value), Map.empty)
        r.status should be(204)
        Groups.content shouldBe empty
      }

      it("should page groups with count=100") {
        (1 to 120).foreach(i => createOktaGroup(s"Group $i"))
        val page1 = api.group.get(root, Map("startIndex" -> "1", "count" -> "100"))
        page1.status should be(200)
        integersNotStrings(page1.body.value)
        page1.body.value.as[ListResponse].value.Resources should have size 100
        val page2 = api.group.get(root, Map("startIndex" -> "101", "count" -> "100"))
        page2.body.value.as[ListResponse].value.Resources should have size 20
      }
    }
  }
}
