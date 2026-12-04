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

/** OneLogin SCIM provisioning client.
  *
  * Flows and payloads from:
  *   - https://developers.onelogin.com/docs/scim/implement-scim-api/
  *   - https://developers.onelogin.com/docs/scim/define-user-schema/
  *   - https://developers.onelogin.com/docs/scim/test-your-scim/
  *
  * Official samples still use SCIM 1.0 schema URNs. This library is SCIM 2.0, so
  * tests use the documented request shapes with `urn:ietf:params:scim:schemas:core:2.0:*`
  * and RFC 7644 PatchOp (as observed from OneLogin in 2020).
  */
class OneLoginClientSpec extends AnyFunSpec with Matchers with OptionValues with BeforeAndAfterEach {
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

  private def statusOkOrNoContent(r: Response): Unit = {
    r.status should (be(204) or be(200))
    ()
  }

  private def createUser(
    userName: String = "jbibinka2@example.com",
    givenName: String = "Justin",
    familyName: String = "Bibinka",
    displayName: String = "jbibinka",
    nickName: String = "Bibi2",
    title: String = "Director of Sanging",
    extra: String = "",
  ): User = {
    val r = api.user.post(
      root,
      Map.empty,
      body = json(
        s"""{
          |"schemas": ["urn:ietf:params:scim:schemas:core:2.0:User"],
          |"externalId": "",
          |"userName": "$userName",
          |"nickName": "$nickName",
          |"name": {"givenName": "$givenName", "familyName": "$familyName"},
          |"displayName": "$displayName",
          |"profileUrl": "https://example.app.com/team/justin",
          |"title": "$title",
          |"timezone": "Pacific Standard Time",
          |"active": true,
          |"emails": [{"value": "$userName", "primary": true}],
          |"groups": []
          |$extra
          |}""".stripMargin
      ),
    )
    r.status should be(201)
    val user = r.body.value.as[User].value
    user.id.isDefined should be(true)
    user
  }

  private def createGroup(displayName: String, membersJson: String = "[]"): Group = {
    val r = api.group.post(
      root,
      Map.empty,
      body = json(
        s"""{
          |"schemas": ["urn:ietf:params:scim:schemas:core:2.0:Group"],
          |"displayName": "$displayName",
          |"members": $membersJson
          |}""".stripMargin
      ),
    )
    r.status should be(201)
    val group = r.body.value.as[Group].value
    group.id.isDefined should be(true)
    group
  }

  private def patchAddMember(groupId: String, userId: String): Response =
    api.group.patch(
      Seq(groupId),
      Map.empty,
      body = json(
        s"""{
          |"schemas": ["urn:ietf:params:scim:api:messages:2.0:PatchOp"],
          |"Operations": [{"op": "add", "path": "members", "value": [{"value": "$userId"}]}]
          |}""".stripMargin
      ),
    )

  private def patchRemoveMember(groupId: String, userId: String): Response =
    api.group.patch(
      Seq(groupId),
      Map.empty,
      body = json(
        s"""{
          |"schemas": ["urn:ietf:params:scim:api:messages:2.0:PatchOp"],
          |"Operations": [{"op": "remove", "path": "members", "value": [{"value": "$userId"}]}]
          |}""".stripMargin
      ),
    )

  describe("OneLogin SCIM client") {
    describe("initial connection") {
      it("should accept a Get User by userName probe for a non-existent user with an empty list") {
        val r = api.user.get(root, Map("filter" -> "userName eq \"never-existing-user\""))
        r.status should be(200)
        val body = r.body.value
        body.asObject.value.values.exists(_.isNull) should be(false)
        val lr = body.as[ListResponse].value
        lr.totalResults should be(0)
        lr.Resources shouldBe empty
      }
    }

    describe("Get User by userName") {
      it("should return the matching user when the user exists") {
        val created = createUser(userName = "ttoure@example.com", nickName = "Titi")
        val r = api.user.get(root, Map("filter" -> "userName eq \"ttoure@example.com\""))
        r.status should be(200)
        val lr = r.body.value.as[ListResponse].value
        lr.totalResults should be(1)
        val user = lr.Resources.head.as[User].value
        user.id.value should be(created.id.value)
        user.rootOrDefault.userName should be("ttoure@example.com")
        user.rootOrDefault.nickName.value should be("Titi")
      }

      it("should return an empty Resources array when the user does not exist") {
        createUser()
        val r = api.user.get(root, Map("filter" -> "userName eq \"missing@example.com\""))
        r.status should be(200)
        val lr = r.body.value.as[ListResponse].value
        lr.totalResults should be(0)
        lr.Resources shouldBe empty
      }
    }

    describe("Create User") {
      it("should create from the documented OneLogin payload and return 201 with an immutable id") {
        val user = createUser()
        val rootUser = user.rootOrDefault
        rootUser.userName should be("jbibinka2@example.com")
        rootUser.nickName.value should be("Bibi2")
        rootUser.name.value.givenName.value should be("Justin")
        rootUser.name.value.familyName.value should be("Bibinka")
        rootUser.displayName.value should be("jbibinka")
        rootUser.title.value should be("Director of Sanging")
        rootUser.timezone.value should be("Pacific Standard Time")
        rootUser.active.value should be(true)
        rootUser.emails.value.head.value.value should be("jbibinka2@example.com")
        rootUser.emails.value.head.primary.value should be(true)
        Users.content should have size 1
      }

      it("should round-trip Core schema fields including formatted name") {
        val r = api.user.post(
          root,
          Map.empty,
          body = json(
            """{
              |"schemas": ["urn:ietf:params:scim:schemas:core:2.0:User"],
              |"userName": "core@example.com",
              |"name": {"givenName": "Taylor", "familyName": "Toure", "formatted": "Taylor Toure"},
              |"active": true
              |}""".stripMargin
          ),
        )
        r.status should be(201)
        val name = r.body.value.as[User].value.rootOrDefault.name.value
        name.givenName.value should be("Taylor")
        name.familyName.value should be("Toure")
        name.formatted.value should be("Taylor Toure")
      }

      it("should round-trip Enterprise attributes (email, title, department, manager)") {
        val r = api.user.post(
          root,
          Map.empty,
          body = json(
            """{
              |"schemas": [
              |  "urn:ietf:params:scim:schemas:core:2.0:User",
              |  "urn:ietf:params:scim:schemas:extension:enterprise:2.0:User"
              |],
              |"userName": "ent@example.com",
              |"name": {"givenName": "Taylor", "familyName": "Toure", "formatted": "Taylor Toure"},
              |"emails": [{"value": "ent@example.com", "type": "work", "primary": true}],
              |"title": "Director of Swagger",
              |"urn:ietf:params:scim:schemas:extension:enterprise:2.0:User": {
              |  "department": "Engineering",
              |  "manager": {"value": "mgr-1", "displayName": "Ada Lovelace"}
              |}
              |}""".stripMargin
          ),
        )
        r.status should be(201)
        val user = r.body.value.as[User].value.rootOrDefault
        user.title.value should be("Director of Swagger")
        user.emails.value.head.`type`.value should be("work")
        val ent = user.enterprise.value
        ent.department.value should be("Engineering")
        ent.manager.value.value should be("mgr-1")
        ent.manager.value.displayName.value should be("Ada Lovelace")
      }

      it("should round-trip custom schema attributes") {
        val r = api.user.post(
          root,
          Map.empty,
          body = json(
            """{
              |"schemas": [
              |  "urn:ietf:params:scim:schemas:core:2.0:User",
              |  "urn:scim:my:custom:schema"
              |],
              |"userName": "custom@example.com",
              |"name": {"givenName": "Vi", "familyName": "Emacs"},
              |"urn:scim:my:custom:schema": {
              |  "vi_or_emacs": "emacs",
              |  "tabs_or_spaces": "spaces"
              |}
              |}""".stripMargin
          ),
        )
        r.status should be(201)
        val ext = r.body.value.hcursor.downField("urn:scim:my:custom:schema")
        ext.downField("vi_or_emacs").as[String].toOption.value should be("emacs")
        ext.downField("tabs_or_spaces").as[String].toOption.value should be("spaces")
      }

      it("should round-trip optional phoneNumbers and locale") {
        val r = api.user.post(
          root,
          Map.empty,
          body = json(
            """{
              |"schemas": ["urn:ietf:params:scim:schemas:core:2.0:User"],
              |"userName": "phone@example.com",
              |"locale": "en-US",
              |"phoneNumbers": [{"value": "+1-555-0100", "type": "work"}],
              |"active": true
              |}""".stripMargin
          ),
        )
        r.status should be(201)
        val user = r.body.value.as[User].value.rootOrDefault
        user.locale.map(_.toLanguageTag).value should be("en-US")
        user.phoneNumbers.value.head.value.value should be("+1-555-0100")
      }

      it("should return 409 uniqueness when creating a duplicate userName") {
        createUser()
        val r = api.user.post(
          root,
          Map.empty,
          body = json(
            """{
              |"schemas": ["urn:ietf:params:scim:schemas:core:2.0:User"],
              |"userName": "jbibinka2@example.com",
              |"name": {"givenName": "Justin", "familyName": "Bibinka"},
              |"active": true
              |}""".stripMargin
          ),
        )
        r.status should be(409)
        r.body.value.hcursor.downField("scimType").as[String].toOption.value should be("uniqueness")
      }
    }

    describe("Get User by ID") {
      it("should return 200 with the user payload including id and location") {
        val created = createUser(userName = "hgolightly@example.com", nickName = "hollyg", displayName = "hollyg")
        val id = created.id.value
        val r = api.user.get(Seq(id), Map.empty)
        r.status should be(200)
        val user = r.body.value.as[User].value
        user.id.value should be(id)
        user.rootOrDefault.userName should be("hgolightly@example.com")
        user.rootOrDefault.nickName.value should be("hollyg")
        r.body.value.hcursor.downField("meta").downField("location").as[String].toOption.value should
          include(s"/Users/$id")
      }

      it("should return 404 for an unknown id") {
        val r = api.user.get(Seq("missing-id"), Map.empty)
        r.status should be(404)
      }
    }

    describe("Update User") {
      it("should PUT profile updates without an id in the body") {
        val created = createUser(userName = "taylor.toure@example.com", nickName = "Titi")
        val id = created.id.value
        val r = api.user.put(
          Seq(id),
          Map.empty,
          body = json(
            """{
              |"schemas": ["urn:ietf:params:scim:schemas:core:2.0:User"],
              |"externalId": "",
              |"userName": "taylor.toure@example.com",
              |"nickName": "Titi",
              |"name": {"givenName": "Taylor", "familyName": "Toure"},
              |"displayName": "ttoure",
              |"profileUrl": "https://example.app.com/team/taylor",
              |"title": "Director of Swagger",
              |"timezone": "Pacific Standard Time",
              |"active": true,
              |"emails": [{"value": "ttoure@example.com", "primary": true}],
              |"groups": []
              |}""".stripMargin
          ),
        )
        r.status should be(200)
        val user = r.body.value.as[User].value
        user.id.value should be(id)
        val rootUser = user.rootOrDefault
        rootUser.userName should be("taylor.toure@example.com")
        rootUser.displayName.value should be("ttoure")
        rootUser.title.value should be("Director of Swagger")
        rootUser.emails.value.head.value.value should be("ttoure@example.com")
      }

      it("should suspend a user with PUT active:false") {
        val created = createUser()
        val id = created.id.value
        val r = api.user.put(
          Seq(id),
          Map.empty,
          body = json(
            s"""{
              |"schemas": ["urn:ietf:params:scim:schemas:core:2.0:User"],
              |"id": "$id",
              |"userName": "jbibinka2@example.com",
              |"active": false
              |}""".stripMargin
          ),
        )
        r.status should be(200)
        r.body.value.as[User].value.rootOrDefault.active.value should be(false)
        Users.content.head.rootOrDefault.active.value should be(false)
      }
    }

    describe("Get Groups") {
      it("should list groups with members and displayName") {
        val user = createUser(userName = "adminatrix@example.com", displayName = "Adminatrix")
        val group = createGroup("Admins", membersJson = s"""[{"value":"${user.id.value}","display":"Adminatrix"}]""")
        createGroup("Default")

        val r = api.group.get(root, Map("count" -> "100", "startIndex" -> "1"))
        r.status should be(200)
        val lr = r.body.value.as[ListResponse].value
        lr.totalResults should be(2)
        val names = lr.Resources.map(_.as[Group].value.rootOrDefault.displayName)
        names should contain allOf ("Admins", "Default")
        val admins = lr.Resources.map(_.as[Group].value).find(_.id.contains(group.id.value)).value
        admins.rootOrDefault.members.value.map(_.value) should contain(user.id.value)
      }
    }

    describe("Create Group") {
      it("should create a group with empty members and return 201 with an immutable id") {
        val group = createGroup("Contractors")
        group.rootOrDefault.displayName should be("Contractors")
        Groups.content should have size 1
      }

      it("should reject a duplicate displayName") {
        createGroup("Contractors")
        val r = api.group.post(
          root,
          Map.empty,
          body = json(
            """{
              |"schemas": ["urn:ietf:params:scim:schemas:core:2.0:Group"],
              |"displayName": "Contractors",
              |"members": []
              |}""".stripMargin
          ),
        )
        r.status should be(409)
      }
    }

    describe("Patch Group") {
      it("should add a member and accept 204 No Content") {
        val user = createUser()
        val group = createGroup("Contractors")
        val r = patchAddMember(group.id.value, user.id.value)
        statusOkOrNoContent(r)
        Groups.content.head.rootOrDefault.members.value.map(_.value) should contain(user.id.value)
      }

      it("should remove a member with op remove on path members") {
        val user = createUser()
        val group = createGroup("Contractors")
        patchAddMember(group.id.value, user.id.value)
        val r = patchRemoveMember(group.id.value, user.id.value)
        statusOkOrNoContent(r)
        Groups.content.head.rootOrDefault.members.getOrElse(Nil).map(_.value) should not contain user.id.value
      }
    }

    describe("Delete User") {
      it("should return 204 and 404 for subsequent GET by id") {
        val user = createUser()
        val id = user.id.value
        val r = api.user.delete(Seq(id), Map.empty)
        r.status should be(204)

        api.user.get(Seq(id), Map.empty).status should be(404)

        val listed = api.user.get(root, Map("filter" -> s"""userName eq "${user.rootOrDefault.userName}""""))
        listed.status should be(200)
        listed.body.value.as[ListResponse].value.totalResults should be(0)
      }
    }

    describe("Get Users pagination") {
      it("should honor count and startIndex (1-based)") {
        (1 to 5).foreach { i =>
          createUser(userName = s"user$i@example.com", givenName = s"U$i", displayName = s"U$i")
        }
        val r = api.user.get(root, Map("count" -> "2", "startIndex" -> "3"))
        r.status should be(200)
        val lr = r.body.value.as[ListResponse].value
        lr.totalResults should be(5)
        lr.Resources should have size 2
        lr.startIndex.value should be(3)
        lr.itemsPerPage.value should be(2)
      }
    }

    describe("documented provisioning flows") {
      it("should create a user after an empty userName lookup") {
        val lookup = api.user.get(root, Map("filter" -> "userName eq \"hans.mueller\""))
        lookup.status should be(200)
        lookup.body.value.as[ListResponse].value.totalResults should be(0)

        val created = api.user.post(
          root,
          Map.empty,
          body = json(
            """{
              |"userName": "peter.meier@example.com",
              |"name": {"givenName": "Peter", "familyName": "Meier"},
              |"schemas": ["urn:ietf:params:scim:schemas:core:2.0:User"],
              |"emails": [{"primary": true, "type": "work", "value": "pm@example.com"}],
              |"active": true
              |}""".stripMargin
          ),
        )
        created.status should be(201)
        val user = created.body.value.as[User].value
        user.id.isDefined should be(true)
        user.rootOrDefault.userName should be("peter.meier@example.com")
      }

      it("should update an existing user found by userName then GET by id") {
        val created = createUser(userName = "hans.mueller")
        val lookup = api.user.get(root, Map("filter" -> "userName eq \"hans.mueller\""))
        lookup.body.value.as[ListResponse].value.totalResults should be(1)
        val id = lookup.body.value.as[ListResponse].value.Resources.head.as[User].value.id.value

        val updated = api.user.put(
          Seq(id),
          Map.empty,
          body = json(
            s"""{
              |"schemas": ["urn:ietf:params:scim:schemas:core:2.0:User"],
              |"id": "$id",
              |"userName": "hans.mueller",
              |"displayName": "Mülli",
              |"active": true
              |}""".stripMargin
          ),
        )
        updated.status should be(200)
        updated.body.value.as[User].value.rootOrDefault.displayName.value should be("Mülli")

        val byId = api.user.get(Seq(id), Map.empty)
        byId.status should be(200)
        byId.body.value.as[User].value.id.value should be(created.id.value)
      }

      it("should create a missing group then patch the user into it, then GET the user") {
        val user = createUser(userName = "peter.meier@example.com")
        val uid = user.id.value

        val put = api.user.put(
          Seq(uid),
          Map.empty,
          body = json(
            s"""{
              |"schemas": ["urn:ietf:params:scim:schemas:core:2.0:User"],
              |"id": "$uid",
              |"userName": "peter.meier@example.com",
              |"active": true,
              |"groups": []
              |}""".stripMargin
          ),
        )
        put.status should be(200)
        put.body.value.as[User].value.rootOrDefault.groups.getOrElse(Nil) shouldBe empty

        val byId = api.user.get(Seq(uid), Map.empty)
        byId.status should be(200)
        byId.body.value.as[User].value.rootOrDefault.groups.getOrElse(Nil) shouldBe empty

        val groups = api.group.get(root, Map("count" -> "100", "startIndex" -> "1"))
        groups.body.value.as[ListResponse].value.totalResults should be(0)

        val group = createGroup("Group C")
        statusOkOrNoContent(patchAddMember(group.id.value, uid))

        val verify = api.user.get(Seq(uid), Map.empty)
        verify.status should be(200)
        Groups.content.head.rootOrDefault.members.value.map(_.value) should contain(uid)
      }

      it("should patch into an existing group when PUT user does not add groups") {
        val user = createUser(userName = "hans.mueller")
        val group = createGroup("Group A")
        val uid = user.id.value

        val put = api.user.put(
          Seq(uid),
          Map.empty,
          body = json(
            s"""{
              |"schemas": ["urn:ietf:params:scim:schemas:core:2.0:User"],
              |"id": "$uid",
              |"userName": "hans.mueller",
              |"active": true
              |}""".stripMargin
          ),
        )
        put.status should be(200)

        val listed = api.group.get(root, Map("count" -> "100", "startIndex" -> "1"))
        listed.body.value.as[ListResponse].value.totalResults should be(1)

        statusOkOrNoContent(patchAddMember(group.id.value, uid))
        Groups.content.head.rootOrDefault.members.value.map(_.value) should contain(uid)
      }

      it("should deactivate by removing group membership then PUT active false") {
        val user = createUser()
        val other = createUser(userName = "other@example.com")
        val group = createGroup(
          "Group A",
          membersJson = s"""[{"value":"${user.id.value}"},{"value":"${other.id.value}"}]""",
        )

        statusOkOrNoContent(patchRemoveMember(group.id.value, user.id.value))
        Groups.content.head.rootOrDefault.members.value.map(_.value) should contain only other.id.value

        val r = api.user.put(
          Seq(user.id.value),
          Map.empty,
          body = json(
            s"""{
              |"schemas": ["urn:ietf:params:scim:schemas:core:2.0:User"],
              |"id": "${user.id.value}",
              |"userName": "${user.rootOrDefault.userName}",
              |"active": false
              |}""".stripMargin
          ),
        )
        r.status should be(200)
        r.body.value.as[User].value.rootOrDefault.active.value should be(false)
      }

      it("should delete after removing group membership") {
        val user = createUser()
        val group = createGroup("Group A", membersJson = s"""[{"value":"${user.id.value}"}]""")
        statusOkOrNoContent(patchRemoveMember(group.id.value, user.id.value))

        api.user.delete(Seq(user.id.value), Map.empty).status should be(204)
        Users.content shouldBe empty
        Groups.content.head.rootOrDefault.members.getOrElse(Nil) shouldBe empty
      }

      it("should sync users with paging") {
        val count = 500
        Users.content = (1 to count).map { i =>
          User(User.Root(userName = s"user-$i", id = Some(s"user-$i")))
        }.toList

        def getThem(pos: Int = 1, pageSize: Int = 100): Seq[User] = {
          val r = api.user.get(root, Map("count" -> pageSize.toString, "startIndex" -> pos.toString))
          r.status should be(200)
          val lr = r.body.value.as[ListResponse].value
          lr.startIndex.getOrElse(1) should be(pos)
          lr.itemsPerPage.value should be(pageSize)
          lr.totalResults should be(count)
          val es = lr.Resources.map(User.apply)
          if pos - 1 + es.size < lr.totalResults then es ++ getThem(pos + es.size, pageSize)
          else es
        }

        val r = getThem()
        r should have size count
        (1 to count).foreach { i =>
          r(i - 1).rootOrDefault.userName should be(s"user-$i")
        }
      }
    }
  }
}
