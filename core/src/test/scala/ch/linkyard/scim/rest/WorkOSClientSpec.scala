package ch.linkyard.scim.rest

import cats.Id
import ch.linkyard.scim.model.Codecs.given
import ch.linkyard.scim.model.Error
import ch.linkyard.scim.model.Group
import ch.linkyard.scim.model.ListResponse
import ch.linkyard.scim.model.Schema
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

/** WorkOS Directory Sync SCIM 2.0 client (IdP → service provider).
  *
  * Request shapes from:
  *   - https://workos.com/guide/implementing-a-generic-scim-client
  *   - https://workos.com/guide/how-scim-provisioning-works
  */
class WorkOSClientSpec extends AnyFunSpec with Matchers with OptionValues with BeforeAndAfterEach {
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

  private def listResponse(r: Response): ListResponse = {
    r.status should be(200)
    r.body.value.as[ListResponse].value
  }

  private def statusOkOrNoContent(r: Response): Unit = {
    r.status should (be(204) or be(200))
    ()
  }

  private val createUserBody =
    """{
      |"schemas": ["urn:ietf:params:scim:schemas:core:2.0:User"],
      |"userName": "jane.doe@example.com",
      |"externalId": "00u2abcXYZ",
      |"name": {"givenName": "Jane", "familyName": "Doe"},
      |"displayName": "Jane Doe",
      |"emails": [{"value": "jane.doe@example.com", "type": "work", "primary": true}],
      |"active": true
      |}""".stripMargin

  private def createWorkOsUser(
    userName: String = "jane.doe@example.com",
    externalId: String = "00u2abcXYZ",
    givenName: String = "Jane",
    familyName: String = "Doe",
    displayName: String = "Jane Doe",
  ): User = {
    val r = api.user.post(
      root,
      Map.empty,
      body = json(
        s"""{
          |"schemas": ["urn:ietf:params:scim:schemas:core:2.0:User"],
          |"userName": "$userName",
          |"externalId": "$externalId",
          |"name": {"givenName": "$givenName", "familyName": "$familyName"},
          |"displayName": "$displayName",
          |"emails": [{"value": "$userName", "type": "work", "primary": true}],
          |"active": true
          |}""".stripMargin
      ),
    )
    r.status should be(201)
    r.body.value.as[User].value
  }

  private def createWorkOsGroup(
    displayName: String = "Engineering",
    externalId: String = "00u2abcLMN",
  ): Group = {
    val r = api.group.post(
      root,
      Map.empty,
      body = json(
        s"""{
          |"schemas": ["urn:ietf:params:scim:schemas:core:2.0:Group"],
          |"displayName": "$displayName",
          |"externalId": "$externalId",
          |"members": []
          |}""".stripMargin
      ),
    )
    r.status should be(201)
    r.body.value.as[Group].value
  }

  private def patchUser(id: String, operationsJson: String): Response =
    api.user.patch(
      Seq(id),
      Map.empty,
      body = json(
        s"""{"schemas":["urn:ietf:params:scim:api:messages:2.0:PatchOp"],"Operations":$operationsJson}"""
      ),
    )

  private def patchGroup(id: String, operationsJson: String): Response =
    api.group.patch(
      Seq(id),
      Map.empty,
      body = json(
        s"""{"schemas":["urn:ietf:params:scim:api:messages:2.0:PatchOp"],"Operations":$operationsJson}"""
      ),
    )

  private def addMembers(groupId: String, userIds: String*): Response =
    patchGroup(
      groupId,
      s"""[{"op":"add","path":"members","value":[${userIds.map(id => s"""{"value":"$id"}""").mkString(",")}]}]""",
    )

  describe("WorkOS SCIM client") {
    describe("discovery") {
      it("should return ServiceProviderConfig with patch and filter supported") {
        val r = api.serviceProviderConfig.get(root, Map.empty)
        r.status should be(200)
        val cfg = r.body.value.as[ch.linkyard.scim.model.ServiceProviderConfiguration].value
        cfg.patch.supported should be(true)
        cfg.filter.supported should be(true)
      }

      it("should list ResourceTypes including User and Group") {
        val lr = listResponse(api.resourceTypes.get(root, Map.empty))
        lr.totalResults should be >= 2
        val ids = lr.Resources.flatMap(_.hcursor.downField("id").as[String].toOption)
        ids should contain("User")
        ids should contain("Group")
      }

      it("should list Schemas including User and Group") {
        val lr = listResponse(api.schemas.get(root, Map.empty))
        lr.totalResults should be >= 2
        val ids = lr.Resources.flatMap(_.hcursor.get[String]("id").toOption)
        ids should contain(Schema.User.asString)
        ids should contain(Schema.Group.asString)
      }
    }

    describe("users") {
      it("should return an empty ListResponse for userName eq filter when missing") {
        val lr = listResponse(api.user.get(root, Map("filter" -> """userName eq "jane.doe@example.com"""")))
        lr.schemas.head should be(Schema.ListResponse)
        lr.totalResults should be(0)
        lr.Resources shouldBe empty
      }

      it("should return an empty ListResponse for externalId eq filter when missing") {
        val lr = listResponse(api.user.get(root, Map("filter" -> """externalId eq "00u2abcXYZ"""")))
        lr.totalResults should be(0)
        lr.Resources shouldBe empty
      }

      it("should create a user from the documented WorkOS POST body") {
        val r = api.user.post(root, Map.empty, body = json(createUserBody))
        r.status should be(201)
        val user = r.body.value.as[User].value
        user.id.isDefined should be(true)
        val rootUser = user.rootOrDefault
        rootUser.userName should be("jane.doe@example.com")
        rootUser.externalId.value should be("00u2abcXYZ")
        rootUser.name.value.givenName.value should be("Jane")
        rootUser.name.value.familyName.value should be("Doe")
        rootUser.displayName.value should be("Jane Doe")
        rootUser.active.value should be(true)
        val email = rootUser.emails.value.head
        email.value.value should be("jane.doe@example.com")
        email.`type`.value should be("work")
        email.primary.value should be(true)
        r.body.value.hcursor.downField("meta").downField("resourceType").as[String].toOption.value should be("User")
        r.body.value.hcursor.downField("meta").downField("location").as[String].toOption.value should
          include(s"/Users/${user.id.value}")
        Users.content should have size 1
      }

      it("should GET the created user by id") {
        val created = createWorkOsUser()
        val r = api.user.get(Seq(created.id.value), Map.empty)
        r.status should be(200)
        val user = r.body.value.as[User].value
        user.id.value should be(created.id.value)
        user.rootOrDefault.userName should be("jane.doe@example.com")
        user.rootOrDefault.externalId.value should be("00u2abcXYZ")
      }

      it("should 404 GET of an unknown user") {
        val r = api.user.get(Seq("directory_user_missing"), Map.empty)
        r.status should be(404)
        val err = r.body.value.as[Error].value
        err.status should be(404)
        err.schemas.head should be(Schema.Error)
      }

      it("should match an existing user by userName eq filter") {
        val created = createWorkOsUser()
        val lr = listResponse(api.user.get(root, Map("filter" -> """userName eq "jane.doe@example.com"""")))
        lr.totalResults should be(1)
        lr.Resources.head.as[User].value.id.value should be(created.id.value)
      }

      it("should match an existing user by externalId eq filter") {
        val created = createWorkOsUser()
        val lr = listResponse(api.user.get(root, Map("filter" -> """externalId eq "00u2abcXYZ"""")))
        lr.totalResults should be(1)
        lr.Resources.head.as[User].value.id.value should be(created.id.value)
      }

      it("should return 409 uniqueness when creating a duplicate userName") {
        createWorkOsUser()
        val r = api.user.post(root, Map.empty, body = json(createUserBody))
        r.status should be(409)
        r.body.value.as[Error].value.scimType.value should be("uniqueness")
      }

      it("should PUT a full user replacement") {
        val created = createWorkOsUser()
        val id = created.id.value
        val r = api.user.put(
          Seq(id),
          Map.empty,
          body = json(
            s"""{
              |"schemas": ["urn:ietf:params:scim:schemas:core:2.0:User"],
              |"id": "$id",
              |"userName": "jane.doe@example.com",
              |"externalId": "00u2abcXYZ",
              |"name": {"givenName": "Jane", "familyName": "Dorian"},
              |"displayName": "Jane Dorian",
              |"emails": [{"value": "jane.doe@example.com", "type": "work", "primary": true}],
              |"active": true
              |}""".stripMargin
          ),
        )
        r.status should be(200)
        val user = r.body.value.as[User].value.rootOrDefault
        user.displayName.value should be("Jane Dorian")
        user.name.value.familyName.value should be("Dorian")
        user.userName should be("jane.doe@example.com")
        user.externalId.value should be("00u2abcXYZ")
      }

      it("should PATCH replace displayName and add a secondary email") {
        val id = createWorkOsUser().id.value
        val r = patchUser(
          id,
          """[
            |{"op":"replace","path":"displayName","value":"Jane D."},
            |{"op":"add","path":"emails","value":[{"value":"jane.d@example.com","type":"other"}]}
            |]""".stripMargin,
        )
        r.status should be(200)
        val user = r.body.value.as[User].value.rootOrDefault
        user.displayName.value should be("Jane D.")
        val emails = user.emails.value
        emails.map(_.value.value) should contain allOf ("jane.doe@example.com", "jane.d@example.com")
        emails.find(_.`type`.contains("other")).value.value.value should be("jane.d@example.com")
        emails.find(_.`type`.contains("work")).value.primary.value should be(true)
      }

      it("should PATCH deactivate with replace path active false") {
        val created = createWorkOsUser()
        val id = created.id.value
        val r = patchUser(id, """[{"op":"replace","path":"active","value":false}]""")
        r.status should (be(200) or be(204))
        val stored = Users.content.find(_.id.contains(id)).value.rootOrDefault
        stored.active.value should be(false)
        api.user.get(Seq(id), Map.empty).body.value.as[User].value.rootOrDefault.active.value should be(false)
        listResponse(api.user.get(root, Map("filter" -> """userName eq "jane.doe@example.com"""")))
          .totalResults should be(1)
      }

      it("should PATCH reactivate with replace path active true") {
        val id = createWorkOsUser().id.value
        patchUser(id, """[{"op":"replace","path":"active","value":false}]""")
        val r = patchUser(id, """[{"op":"replace","path":"active","value":true}]""")
        r.status should (be(200) or be(204))
        Users.content.find(_.id.contains(id)).value.rootOrDefault.active.value should be(true)
      }

      it("should DELETE a user with 204 and 404 on subsequent GET") {
        val id = createWorkOsUser().id.value
        api.user.delete(Seq(id), Map.empty).status should be(204)
        api.user.get(Seq(id), Map.empty).status should be(404)
        listResponse(api.user.get(root, Map("filter" -> """userName eq "jane.doe@example.com"""")))
          .totalResults should be(0)
      }

      it("should 404 DELETE of an unknown user") {
        api.user.delete(Seq("directory_user_missing"), Map.empty).status should be(404)
      }

      it("should page Users with startIndex and count") {
        (1 to 25).foreach { i =>
          createWorkOsUser(userName = s"user$i@example.com", externalId = s"ext-$i", givenName = s"U$i")
        }
        val page1 = listResponse(api.user.get(root, Map("startIndex" -> "1", "count" -> "20")))
        page1.totalResults should be(25)
        page1.Resources should have size 20
        val page2 = listResponse(api.user.get(root, Map("startIndex" -> "21", "count" -> "20")))
        page2.totalResults should be(25)
        page2.Resources should have size 5
      }

      it("should create only after confirming GET /Users does not already have the user") {
        val lookup = listResponse(api.user.get(root, Map("filter" -> """userName eq "jane.doe@example.com"""")))
        lookup.totalResults should be(0)
        createWorkOsUser()
        listResponse(api.user.get(root, Map("filter" -> """externalId eq "00u2abcXYZ""""))).totalResults should be(1)
      }
    }

    describe("groups") {
      it("should create a group empty of members from the documented WorkOS POST body") {
        val r = api.group.post(
          root,
          Map.empty,
          body = json(
            """{
              |"schemas": ["urn:ietf:params:scim:schemas:core:2.0:Group"],
              |"displayName": "Engineering",
              |"externalId": "00u2abcLMN",
              |"members": []
              |}""".stripMargin
          ),
        )
        r.status should be(201)
        val group = r.body.value.as[Group].value
        group.id.isDefined should be(true)
        group.rootOrDefault.displayName should be("Engineering")
        group.rootOrDefault.externalId.value should be("00u2abcLMN")
        group.rootOrDefault.members.getOrElse(Nil) shouldBe empty
        r.body.value.hcursor.downField("meta").downField("resourceType").as[String].toOption.value should be("Group")
      }

      it("should GET a group by id") {
        val created = createWorkOsGroup()
        val r = api.group.get(Seq(created.id.value), Map.empty)
        r.status should be(200)
        r.body.value.as[Group].value.rootOrDefault.displayName should be("Engineering")
      }

      it("should 404 GET of an unknown group") {
        api.group.get(Seq("directory_group_missing"), Map.empty).status should be(404)
      }

      it("should reject a duplicate group displayName with 409") {
        createWorkOsGroup()
        val r = api.group.post(
          root,
          Map.empty,
          body = json(
            """{
              |"schemas": ["urn:ietf:params:scim:schemas:core:2.0:Group"],
              |"displayName": "Engineering",
              |"externalId": "other-ext",
              |"members": []
              |}""".stripMargin
          ),
        )
        r.status should be(409)
      }

      it("should PATCH add members by WorkOS user id") {
        val user = createWorkOsUser()
        val group = createWorkOsGroup()
        val r = addMembers(group.id.value, user.id.value)
        statusOkOrNoContent(r)
        val members = Groups.content.find(_.id.contains(group.id.value)).value.rootOrDefault.members.value
        members.map(_.value) should contain(user.id.value)
      }

      it("should PATCH add several members in one request") {
        val jane = createWorkOsUser()
        val john = createWorkOsUser("john.doe@example.com", "00u2abcAAA", "John", "Doe", "John Doe")
        val group = createWorkOsGroup()
        statusOkOrNoContent(addMembers(group.id.value, jane.id.value, john.id.value))
        val members = Groups.content.find(_.id.contains(group.id.value)).value.rootOrDefault.members.value.map(_.value)
        members should contain allOf (jane.id.value, john.id.value)
      }

      it("should PATCH add members in chunks") {
        val a = createWorkOsUser("a@example.com", "ext-a", "A", "User", "A")
        val b = createWorkOsUser("b@example.com", "ext-b", "B", "User", "B")
        val c = createWorkOsUser("c@example.com", "ext-c", "C", "User", "C")
        val gid = createWorkOsGroup().id.value
        statusOkOrNoContent(addMembers(gid, a.id.value))
        statusOkOrNoContent(addMembers(gid, b.id.value, c.id.value))
        Groups.content.find(_.id.contains(gid)).value.rootOrDefault.members.value.map(_.value) should
          contain allOf (a.id.value, b.id.value, c.id.value)
      }

      it("should PATCH remove a member with members[value eq id] filter") {
        val user = createWorkOsUser()
        val gid = createWorkOsGroup().id.value
        statusOkOrNoContent(addMembers(gid, user.id.value))
        val r = patchGroup(gid, s"""[{"op":"remove","path":"members[value eq \\"${user.id.value}\\"]"}]""")
        statusOkOrNoContent(r)
        Groups.content.find(_.id.contains(gid)).value.rootOrDefault.members.getOrElse(Nil).map(_.value) should
          not contain user.id.value
      }

      it("should GET the group after membership changes") {
        val user = createWorkOsUser()
        val gid = createWorkOsGroup().id.value
        statusOkOrNoContent(addMembers(gid, user.id.value))
        val afterAdd = api.group.get(Seq(gid), Map.empty).body.value.as[Group].value.rootOrDefault.members.value
        afterAdd.map(_.value) should contain(user.id.value)
        statusOkOrNoContent(patchGroup(gid, s"""[{"op":"remove","path":"members[value eq \\"${user.id.value}\\"]"}]"""))
        api.group.get(Seq(gid), Map.empty).body.value.as[Group].value.rootOrDefault.members.getOrElse(Nil) shouldBe empty
      }

      it("should PUT replace a group") {
        val user = createWorkOsUser()
        val gid = createWorkOsGroup().id.value
        val r = api.group.put(
          Seq(gid),
          Map.empty,
          body = json(
            s"""{
              |"schemas": ["urn:ietf:params:scim:schemas:core:2.0:Group"],
              |"displayName": "Platform",
              |"externalId": "00u2abcLMN",
              |"members": [{"value": "${user.id.value}"}]
              |}""".stripMargin
          ),
        )
        r.status should be(200)
        val updated = r.body.value.as[Group].value.rootOrDefault
        updated.displayName should be("Platform")
        updated.members.value.map(_.value) should contain(user.id.value)
      }

      it("should DELETE a group with 204 and 404 on subsequent GET") {
        val id = createWorkOsGroup().id.value
        api.group.delete(Seq(id), Map.empty).status should be(204)
        api.group.get(Seq(id), Map.empty).status should be(404)
      }

      it("should 404 DELETE of an unknown group") {
        api.group.delete(Seq("directory_group_missing"), Map.empty).status should be(404)
      }

      it("should page Groups with startIndex and count") {
        (1 to 12).foreach(i => createWorkOsGroup(s"Team $i", s"ext-g-$i"))
        val page1 = listResponse(api.group.get(root, Map("startIndex" -> "1", "count" -> "10")))
        page1.totalResults should be(12)
        page1.Resources should have size 10
        val page2 = listResponse(api.group.get(root, Map("startIndex" -> "11", "count" -> "10")))
        page2.Resources should have size 2
      }
    }

    describe("documented provisioning flows") {
      it("should add group members only after GET confirms the user exists") {
        val user = createWorkOsUser()
        val uid = user.id.value
        api.user.get(Seq(uid), Map.empty).status should be(200)
        val group = createWorkOsGroup()
        api.group.get(Seq(group.id.value), Map.empty).status should be(200)
        statusOkOrNoContent(addMembers(group.id.value, uid))
        Groups.content.head.rootOrDefault.members.value.map(_.value) should contain(uid)
      }

      it("should remove group memberships before deactivating a user") {
        val user = createWorkOsUser()
        val other = createWorkOsUser("john.doe@example.com", "00u2abcAAA", "John", "Doe", "John Doe")
        val gid = createWorkOsGroup().id.value
        statusOkOrNoContent(addMembers(gid, user.id.value, other.id.value))

        statusOkOrNoContent(patchGroup(gid, s"""[{"op":"remove","path":"members[value eq \\"${user.id.value}\\"]"}]"""))
        Groups.content.find(_.id.contains(gid)).value.rootOrDefault.members.value.map(_.value) should
          contain only other.id.value

        statusOkOrNoContent(patchUser(user.id.value, """[{"op":"replace","path":"active","value":false}]"""))
        Users.content.find(_.id.contains(user.id.value)).value.rootOrDefault.active.value should be(false)
      }

      it("should republish group memberships after reactivating a user") {
        val user = createWorkOsUser()
        val gid = createWorkOsGroup().id.value
        statusOkOrNoContent(addMembers(gid, user.id.value))
        statusOkOrNoContent(patchGroup(gid, s"""[{"op":"remove","path":"members[value eq \\"${user.id.value}\\"]"}]"""))
        statusOkOrNoContent(patchUser(user.id.value, """[{"op":"replace","path":"active","value":false}]"""))

        statusOkOrNoContent(patchUser(user.id.value, """[{"op":"replace","path":"active","value":true}]"""))
        statusOkOrNoContent(addMembers(gid, user.id.value))
        Groups.content.find(_.id.contains(gid)).value.rootOrDefault.members.value.map(_.value) should
          contain(user.id.value)
        Users.content.find(_.id.contains(user.id.value)).value.rootOrDefault.active.value should be(true)
      }

      it("should remove group memberships then permanently delete the user") {
        val user = createWorkOsUser()
        val gid = createWorkOsGroup().id.value
        statusOkOrNoContent(addMembers(gid, user.id.value))
        statusOkOrNoContent(patchGroup(gid, s"""[{"op":"remove","path":"members[value eq \\"${user.id.value}\\"]"}]"""))
        api.user.delete(Seq(user.id.value), Map.empty).status should be(204)
        Users.content shouldBe empty
        Groups.content.find(_.id.contains(gid)).value.rootOrDefault.members.getOrElse(Nil) shouldBe empty
      }
    }
  }
}
