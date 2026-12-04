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

/** Microsoft Entra provisioning service request shapes (default dialect and aadOptscim062020).
  *
  * @see https://learn.microsoft.com/en-us/entra/identity/app-provisioning/use-scim-to-provision-users-and-groups
  * @see https://learn.microsoft.com/en-us/entra/identity/app-provisioning/application-provisioning-config-problem-scim-compatibility
  */
class EntraClientSpec extends AnyFunSpec with Matchers with OptionValues with BeforeAndAfterEach {
  private implicit object Users extends MockUserStore
  private implicit object Groups extends MockOptimizedGroupStore

  private val urlRoot = "https://host.local/scim/v2"
  private val api = RestApi[Id](UrlConfig(urlRoot))
  private val root: Path = Seq.empty

  override def beforeEach(): Unit = {
    Users.content = Seq.empty
    Groups.content = Seq.empty
  }

  private def body(json: String): Json = parse(json).value

  private def createUser(json: String = defaultCreateUser): User = {
    val r = api.user.post(root, Map.empty, body = body(json))
    r.status should be(201)
    r.body.value.as[User].value
  }

  private def createGroup(json: String = defaultCreateGroup): Group = {
    val r = api.group.post(root, Map.empty, body = body(json))
    r.status should be(201)
    r.body.value.as[Group].value
  }

  private def listResponse(r: Response): ListResponse = {
    r.status should be(200)
    r.body.value.as[ListResponse].value
  }

  private def patchUser(id: String, operationsJson: String): Response =
    api.user.patch(
      Seq(id),
      Map.empty,
      body = body(s"""{"schemas":["urn:ietf:params:scim:api:messages:2.0:PatchOp"],"Operations":$operationsJson}"""),
    )

  private def patchGroup(id: String, operationsJson: String): Response =
    api.group.patch(
      Seq(id),
      Map.empty,
      body = body(s"""{"schemas":["urn:ietf:params:scim:api:messages:2.0:PatchOp"],"Operations":$operationsJson}"""),
    )

  private val defaultCreateUser =
    """{
      |"schemas":["urn:ietf:params:scim:schemas:core:2.0:User","urn:ietf:params:scim:schemas:extension:enterprise:2.0:User"],
      |"externalId":"0a21f0f2-8d2a-4f8e-bf98-7363c4aed4ef",
      |"userName":"Test_User_00aa00aa-bb11-cc22-dd33-44ee44ee44ee",
      |"active":true,
      |"emails":[{"primary":true,"type":"work","value":"Test_User_11bb11bb-cc22-dd33-ee44-55ff55ff55ff@testuser.com"}],
      |"meta":{"resourceType":"User"},
      |"name":{"formatted":"givenName familyName","familyName":"familyName","givenName":"givenName"},
      |"roles":[],
      |"phoneNumbers":[{"type":"work","value":"55555555555"}]
      |}""".stripMargin

  private val defaultCreateGroup =
    """{
      |"schemas":["urn:ietf:params:scim:schemas:core:2.0:Group","http://schemas.microsoft.com/2006/11/ResourceManagement/ADSCIM/2.0/Group"],
      |"externalId":"8aa1a0c0-c4c3-4bc0-b4a5-2ef676900159",
      |"displayName":"displayName",
      |"meta":{"resourceType":"Group"}
      |}""".stripMargin

  describe("Entra ID discovery / test connection") {
    it("should return ServiceProviderConfig") {
      val r = api.serviceProviderConfig.get(root, Map.empty)
      r.status should be(200)
      val cfg = r.body.value.as[ch.linkyard.scim.model.ServiceProviderConfiguration].value
      cfg.patch.supported should be(true)
      cfg.filter.supported should be(true)
    }

    it("should list ResourceTypes") {
      val lr = listResponse(api.resourceTypes.get(root, Map.empty))
      lr.totalResults should be >= 2
      val ids = lr.Resources.flatMap(_.hcursor.downField("id").as[String].toOption)
      ids should contain("User")
      ids should contain("Group")
    }

    it("should discover schemas as ListResponse") {
      val lr = listResponse(api.schemas.get(root, Map.empty))
      lr.totalResults should be >= 2
      val ids = lr.Resources.flatMap(_.hcursor.get[String]("id").toOption)
      ids should contain(Schema.User.asString)
      ids should contain(Schema.Group.asString)
    }

    it("should probe a random user and group with empty ListResponse") {
      val users = listResponse(api.user.get(root, Map("filter" -> "userName eq \"never-existing-user\"")))
      users.totalResults should be(0)
      users.Resources shouldBe empty
      users.schemas.head should be(Schema.ListResponse)

      val groups = listResponse(api.group.get(
        root,
        Map("filter" -> "displayName eq \"never-existing-group\"", "excludedAttributes" -> "members"),
      ))
      groups.totalResults should be(0)
      groups.Resources shouldBe empty
    }

    it("should answer Test Connection when matching attr is userName with a random GUID") {
      createUser()
      val lr = listResponse(api.user.get(
        root,
        Map("filter" -> "userName eq \"a1b2c3d4-e5f6-7890-abcd-ef1234567890\""),
      ))
      lr.totalResults should be(0)
      lr.Resources shouldBe empty
    }
  }

  describe("Entra ID user operations") {
    it("should create a user with 201, id, and values as sent") {
      val r = api.user.post(root, Map.empty, body = body(defaultCreateUser))
      r.status should be(201)
      val user = r.body.value.as[User].value
      user.id.isDefined should be(true)
      val rootUser = user.rootOrDefault
      rootUser.externalId.value should be("0a21f0f2-8d2a-4f8e-bf98-7363c4aed4ef")
      rootUser.userName should be("Test_User_00aa00aa-bb11-cc22-dd33-44ee44ee44ee")
      rootUser.active.value should be(true)
      rootUser.emails.value.head.value.value should
        be("Test_User_11bb11bb-cc22-dd33-ee44-55ff55ff55ff@testuser.com")
      rootUser.phoneNumbers.value.head.value.value should be("55555555555")
      Users.content.head.rootOrDefault.externalId.value should be("0a21f0f2-8d2a-4f8e-bf98-7363c4aed4ef")
    }

    it("should reject a duplicate user with 409") {
      createUser()
      val r = api.user.post(root, Map.empty, body = body(defaultCreateUser))
      r.status should be(409)
      r.body.value.as[Error].value.scimType.value should be("uniqueness")
    }

    it("should GET a known user by id") {
      val created = createUser()
      val id = created.id.value
      val r = api.user.get(Seq(id), Map.empty)
      r.status should be(200)
      val user = r.body.value.as[User].value
      user.id.value should be(id)
      user.rootOrDefault.userName should be("Test_User_00aa00aa-bb11-cc22-dd33-44ee44ee44ee")
    }

    it("should 404 GET of an unknown user") {
      val r = api.user.get(Seq("5171a35d82074e068ce2"), Map.empty)
      r.status should be(404)
      val err = r.body.value.as[Error].value
      err.status should be(404)
      err.schemas.head should be(Schema.Error)
    }

    it("should query users by userName") {
      val created = createUser()
      val lr = listResponse(api.user.get(
        root,
        Map("filter" -> "userName eq \"Test_User_00aa00aa-bb11-cc22-dd33-44ee44ee44ee\""),
      ))
      lr.totalResults should be(1)
      lr.Resources.head.as[User].value.id.value should be(created.id.value)
    }

    it("should query users by externalId") {
      val created = createUser()
      val lr = listResponse(api.user.get(
        root,
        Map("filter" -> "externalId eq \"0a21f0f2-8d2a-4f8e-bf98-7363c4aed4ef\""),
      ))
      lr.totalResults should be(1)
      lr.Resources.head.as[User].value.id.value should be(created.id.value)
    }

    it("should query users by work email") {
      val created = createUser()
      val lr = listResponse(api.user.get(
        root,
        Map("filter" -> "emails[type eq \"work\"].value eq \"Test_User_11bb11bb-cc22-dd33-ee44-55ff55ff55ff@testuser.com\""),
      ))
      lr.totalResults should be(1)
      lr.Resources.head.as[User].value.id.value should be(created.id.value)
    }

    it("should combine eq filters with and") {
      createUser()
      val lr = listResponse(api.user.get(
        root,
        Map("filter" -> "userName eq \"Test_User_00aa00aa-bb11-cc22-dd33-44ee44ee44ee\" and externalId eq \"0a21f0f2-8d2a-4f8e-bf98-7363c4aed4ef\""),
      ))
      lr.totalResults should be(1)
    }

    it("should return ListResponse with zero results") {
      val lr = listResponse(api.user.get(root, Map("filter" -> "userName eq \"non-existent user\"")))
      lr.totalResults should be(0)
      lr.Resources shouldBe empty
    }

    it("should PATCH work email and familyName (documented multi-valued update)") {
      val id = createUser().id.value
      val r = patchUser(
        id,
        """[
          |{"op":"Replace","path":"emails[type eq \"work\"].value","value":"updatedEmail@microsoft.com"},
          |{"op":"Replace","path":"name.familyName","value":"updatedFamilyName"}
          |]""".stripMargin,
      )
      r.status should be(200)
      val user = r.body.value.as[User].value.rootOrDefault
      user.emails.value.find(_.`type`.contains("work")).value.value.value should be("updatedEmail@microsoft.com")
      user.name.value.familyName.value should be("updatedFamilyName")
    }

    it("should PATCH userName (documented single-valued update)") {
      val id = createUser().id.value
      val r = patchUser(
        id,
        """[{"op":"Replace","path":"userName","value":"5b50642d-79fc-4410-9e90-4c077cdd1a59@testuser.com"}]""",
      )
      r.status should be(200)
      r.body.value.as[User].value.rootOrDefault.userName should
        be("5b50642d-79fc-4410-9e90-4c077cdd1a59@testuser.com")
      val lr = listResponse(api.user.get(
        root,
        Map("filter" -> "userName eq \"5b50642d-79fc-4410-9e90-4c077cdd1a59@testuser.com\""),
      ))
      lr.totalResults should be(1)
    }

    it("should disable with documented boolean false and still return the user") {
      val created = createUser()
      val id = created.id.value
      val r = patchUser(id, """[{"op":"Replace","path":"active","value":false}]""")
      r.status should be(200)
      r.body.value.as[User].value.rootOrDefault.active.value should be(false)
      api.user.get(Seq(id), Map.empty).body.value.as[User].value.rootOrDefault.active.value should be(false)
      listResponse(api.user.get(
        root,
        Map("filter" -> "userName eq \"Test_User_00aa00aa-bb11-cc22-dd33-44ee44ee44ee\""),
      )).totalResults should be(1)
    }

    it("should DELETE a user with 204") {
      val id = createUser().id.value
      val r = api.user.delete(Seq(id), Map.empty)
      r.status should be(204)
      api.user.get(Seq(id), Map.empty).status should be(404)
    }

    it("should page Users") {
      (1 to 25).foreach { i =>
        api.user.post(
          root,
          Map.empty,
          body = body(
            s"""{"schemas":["urn:ietf:params:scim:schemas:core:2.0:User"],"userName":"user-$i","externalId":"ext-$i"}"""
          ),
        ).status should be(201)
      }
      val page1 = listResponse(api.user.get(root, Map("startIndex" -> "1", "count" -> "20")))
      page1.totalResults should be(25)
      page1.Resources should have size 20
      val page2 = listResponse(api.user.get(root, Map("startIndex" -> "21", "count" -> "20")))
      page2.totalResults should be(25)
      page2.Resources should have size 5
    }
  }

  describe("Entra ID group operations") {
    it("should create a group with 201 and round-trip externalId") {
      val r = api.group.post(root, Map.empty, body = body(defaultCreateGroup))
      r.status should be(201)
      val group = r.body.value.as[Group].value
      group.id.isDefined should be(true)
      group.rootOrDefault.externalId.value should be("8aa1a0c0-c4c3-4bc0-b4a5-2ef676900159")
      group.rootOrDefault.displayName should be("displayName")
    }

    it("should reject a duplicate group with 409") {
      createGroup()
      val r = api.group.post(root, Map.empty, body = body(defaultCreateGroup))
      r.status should be(409)
    }

    it("should GET a group by id with excludedAttributes=members") {
      val created = createGroup()
      val id = created.id.value
      Groups.content = Groups.content.map { g =>
        Group(g.rootOrDefault.copy(members = Some(Seq(Group.Member("u-1")))))
      }
      val r = api.group.get(Seq(id), Map("excludedAttributes" -> "members"))
      r.status should be(200)
      val json = r.body.value
      json.hcursor.downField("members").succeeded should be(false)
      json.hcursor.downField("displayName").as[String].toOption.value should be("displayName")
    }

    it("should query groups by displayName excluding members") {
      createGroup()
      val lr = listResponse(api.group.get(
        root,
        Map("filter" -> "displayName eq \"displayName\"", "excludedAttributes" -> "members"),
      ))
      lr.totalResults should be(1)
      lr.Resources.head.hcursor.downField("members").succeeded should be(false)
      lr.Resources.head.hcursor.downField("displayName").as[String].toOption.value should be("displayName")
    }

    it("should PATCH Add group externalId as a string") {
      val created = api.group.post(
        root,
        Map.empty,
        body = body(
          """{"schemas":["urn:ietf:params:scim:schemas:core:2.0:Group"],"displayName":"Engineering"}"""
        ),
      )
      val id = created.body.value.as[Group].value.id.value
      val r = patchGroup(
        id,
        """[{"op":"add","path":"externalId","value":"11111111-2222-3333-4444-555555555555"}]""",
      )
      r.status should (be(204) or be(200))
      Groups.content.find(_.id.contains(id)).value.rootOrDefault.externalId.value should
        be("11111111-2222-3333-4444-555555555555")
    }

    it("should PATCH group displayName") {
      val id = createGroup().id.value
      val r = patchGroup(
        id,
        """[{"op":"Replace","path":"displayName","value":"1879db59-3bdf-4490-ad68-ab880a269474updatedDisplayName"}]""",
      )
      r.status should (be(204) or be(200))
      Groups.content.find(_.id.contains(id)).value.rootOrDefault.displayName should
        be("1879db59-3bdf-4490-ad68-ab880a269474updatedDisplayName")
    }

    it("should add a group member with $ref null") {
      val uid = createUser().id.value
      val gid = createGroup().id.value
      val r = patchGroup(
        gid,
        s"""[{"op":"Add","path":"members","value":[{"$$ref":null,"value":"$uid"}]}]""",
      )
      r.status should (be(204) or be(200))
      Groups.content.find(_.id.contains(gid)).value.rootOrDefault.members.value.map(_.value) should contain(uid)
    }

    it("should DELETE a group with 204") {
      val id = createGroup().id.value
      api.group.delete(Seq(id), Map.empty).status should be(204)
      api.group.get(Seq(id), Map.empty).status should be(404)
    }
  }

  describe("Entra default PATCH dialect (without aadOptscim062020)") {
    it("should PATCH add preferredLanguage and replace displayName in one request") {
      val id = createUser().id.value
      val r = patchUser(
        id,
        """[
          |{"op":"add","path":"preferredLanguage","value":"fr-FR"},
          |{"op":"replace","path":"displayName","value":"Ada Lovelace"}
          |]""".stripMargin,
      )
      r.status should be(200)
      val user = r.body.value.as[User].value.rootOrDefault
      user.preferredLanguage.value should be("fr-FR")
      user.displayName.value should be("Ada Lovelace")
    }

    it("should PATCH Add nickName as a string") {
      val id = createUser().id.value
      val r = patchUser(id, """[{"op":"Add","path":"nickName","value":"Babs"}]""")
      r.status should be(200)
      r.body.value.as[User].value.rootOrDefault.nickName.value should be("Babs")
    }

    it("should PATCH Add externalId as a string") {
      val created = api.user.post(
        root,
        Map.empty,
        body = body("""{"schemas":["urn:ietf:params:scim:schemas:core:2.0:User"],"userName":"bjensen@example.com"}"""),
      )
      val id = created.body.value.as[User].value.id.value
      val r = patchUser(id, """[{"op":"Add","path":"externalId","value":"entra-object-id"}]""")
      r.status should be(200)
      r.body.value.as[User].value.rootOrDefault.externalId.value should be("entra-object-id")
    }

    it("should deactivate with active string False") {
      val id = createUser().id.value
      val r = patchUser(id, """[{"op":"Replace","path":"active","value":"False"}]""")
      r.status should be(200)
      r.body.value.as[User].value.rootOrDefault.active.value should be(false)
    }

    it("should reactivate with active string True") {
      val id = createUser().id.value
      patchUser(id, """[{"op":"Replace","path":"active","value":"False"}]""")
      val r = patchUser(id, """[{"op":"Replace","path":"active","value":"True"}]""")
      r.status should be(200)
      r.body.value.as[User].value.rootOrDefault.active.value should be(true)
    }

    it("should replace multiple attributes with capitalized op and paths") {
      val id = createUser().id.value
      val r = patchUser(
        id,
        """[
          |{"op":"Replace","path":"displayName","value":"Pvlo"},
          |{"op":"Replace","path":"emails[type eq \"work\"].value","value":"TestBcwqnm@test.microsoft.com"},
          |{"op":"Replace","path":"name.givenName","value":"Gtfd"},
          |{"op":"Replace","path":"name.familyName","value":"Pkqf"},
          |{"op":"Replace","path":"externalId","value":"Eqpj"},
          |{"op":"Replace","path":"urn:ietf:params:scim:schemas:extension:enterprise:2.0:User:employeeNumber","value":"Eqpj"}
          |]""".stripMargin,
      )
      r.status should be(200)
      val user = r.body.value.as[User].value.rootOrDefault
      user.displayName.value should be("Pvlo")
      user.emails.value.find(_.`type`.contains("work")).value.value.value should be("TestBcwqnm@test.microsoft.com")
      user.name.value.givenName.value should be("Gtfd")
      user.name.value.familyName.value should be("Pkqf")
      user.externalId.value should be("Eqpj")
      user.enterprise.value.employeeNumber.value should be("Eqpj")
    }

    it("should add a work email when none exists") {
      val created = api.user.post(
        root,
        Map.empty,
        body = body("""{"schemas":["urn:ietf:params:scim:schemas:core:2.0:User"],"userName":"bjensen@example.com"}"""),
      )
      val id = created.body.value.as[User].value.id.value
      val r = patchUser(
        id,
        """[{"op":"Replace","path":"emails[type eq \"work\"].value","value":"updatedEmail@microsoft.com"}]""",
      )
      r.status should be(200)
      val work = r.body.value.as[User].value.rootOrDefault.emails.value.find(_.`type`.contains("work")).value
      work.value.value should be("updatedEmail@microsoft.com")
    }

    it("should add manager from a one-element array") {
      val id = createUser().id.value
      val r = patchUser(
        id,
        """[{"op":"Add","path":"manager","value":[{"$ref":null,"value":"00aa00aa-bb11-cc22-dd33-44ee44ee44ee"}]}]""",
      )
      r.status should be(200)
      r.body.value.as[User].value.rootOrDefault.enterprise.value.manager.value.value should
        be("00aa00aa-bb11-cc22-dd33-44ee44ee44ee")
      r.body.value.hcursor.downField("manager").succeeded should be(false)
    }

    it("should add manager from a bare id string") {
      val id = createUser().id.value
      val r = patchUser(id, """[{"op":"Add","path":"manager","value":"00aa00aa-bb11-cc22-dd33-44ee44ee44ee"}]""")
      r.status should be(200)
      r.body.value.as[User].value.rootOrDefault.enterprise.value.manager.value.value should
        be("00aa00aa-bb11-cc22-dd33-44ee44ee44ee")
    }

    it("should clear manager with empty-string replace") {
      val id = createUser().id.value
      patchUser(id, """[{"op":"Add","path":"manager","value":"00aa00aa-bb11-cc22-dd33-44ee44ee44ee"}]""")
      val r = patchUser(id, """[{"op":"Replace","path":"manager","value":""}]""")
      r.status should be(200)
      r.body.value.as[User].value.rootOrDefault.enterprise.flatMap(_.manager) should be(None)
      r.body.value.hcursor.downField("manager").succeeded should be(false)
    }

    it("should create a user with string active False") {
      val r = api.user.post(
        root,
        Map.empty,
        body = body(
          """{"schemas":["urn:ietf:params:scim:schemas:core:2.0:User"],"userName":"inactive@example.com","active":"False"}"""
        ),
      )
      r.status should be(201)
      r.body.value.as[User].value.rootOrDefault.active.value should be(false)
    }

    it("should remove only the listed group member (value array, no filter)") {
      val uid = createUser().id.value
      val other = api.user.post(
        root,
        Map.empty,
        body = body("""{"schemas":["urn:ietf:params:scim:schemas:core:2.0:User"],"userName":"other@example.com"}"""),
      ).body.value.as[User].value.id.value
      val gid = createGroup().id.value
      patchGroup(gid, s"""[{"op":"Add","path":"members","value":[{"value":"$uid"},{"value":"$other"}]}]""")
      Groups.content.find(_.id.contains(gid)).value.rootOrDefault.members.value.map(_.value) should contain allOf (
        uid,
        other,
      )

      val r = patchGroup(
        gid,
        s"""[{"op":"Remove","path":"members","value":[{"$$ref":null,"value":"$uid"}]}]""",
      )
      r.status should (be(204) or be(200))
      val members = Groups.content.find(_.id.contains(gid)).value.rootOrDefault.members.value.map(_.value)
      members should not contain uid
      members should contain(other)
    }
  }

  describe("Entra aadOptscim062020 PATCH dialect") {
    it("should deactivate with lowercase op and boolean false") {
      val id = createUser().id.value
      val r = patchUser(id, """[{"op":"replace","path":"active","value":false}]""")
      r.status should be(200)
      r.body.value.as[User].value.rootOrDefault.active.value should be(false)
    }

    it("should add nickName with lowercase op") {
      val id = createUser().id.value
      val r = patchUser(id, """[{"op":"add","path":"nickName","value":"Babs"}]""")
      r.status should be(200)
      r.body.value.as[User].value.rootOrDefault.nickName.value should be("Babs")
    }

    it("should apply pathless replace with dotted and URN keys") {
      val id = createUser().id.value
      val r = patchUser(
        id,
        """[
          |{"op":"replace","path":"emails[type eq \"work\"].value","value":"TestMhvaes@test.microsoft.com"},
          |{"op":"replace","value":{"displayName":"Bjfe","name.givenName":"Kkom","name.familyName":"Unua","urn:ietf:params:scim:schemas:extension:enterprise:2.0:User:employeeNumber":"Aklq"}}
          |]""".stripMargin,
      )
      r.status should be(200)
      val user = r.body.value.as[User].value.rootOrDefault
      user.displayName.value should be("Bjfe")
      user.name.value.givenName.value should be("Kkom")
      user.name.value.familyName.value should be("Unua")
      user.enterprise.value.employeeNumber.value should be("Aklq")
      user.emails.value.find(_.`type`.contains("work")).value.value.value should be("TestMhvaes@test.microsoft.com")
    }

    it("should remove a group member with a filtered path") {
      val uid = createUser().id.value
      val gid = createGroup().id.value
      patchGroup(gid, s"""[{"op":"Add","path":"members","value":[{"value":"$uid"}]}]""")
      val r = patchGroup(gid, s"""[{"op":"remove","path":"members[value eq \\"$uid\\"]"}]""")
      r.status should (be(204) or be(200))
      Groups.content.find(_.id.contains(gid)).value.rootOrDefault.members.value.map(_.value) should not contain uid
    }
  }
}
