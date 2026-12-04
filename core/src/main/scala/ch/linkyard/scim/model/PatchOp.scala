package ch.linkyard.scim.model

import cats.implicits.*
import ch.linkyard.scim.model.Filter.And
import ch.linkyard.scim.model.Filter.AttributePath
import ch.linkyard.scim.model.Filter.AttributeSelector
import ch.linkyard.scim.model.Filter.BooleanValue
import ch.linkyard.scim.model.Filter.Comparison
import ch.linkyard.scim.model.Filter.FilteredAttributePath
import ch.linkyard.scim.model.Filter.NumberValue
import ch.linkyard.scim.model.Filter.StringValue
import ch.linkyard.scim.model.PatchOp.Operation
import io.circe.Json
import io.circe.JsonObject
import io.circe.optics.JsonPath
import io.circe.optics.JsonPath.*

/** RFC 7644 3.5.2 */
case class PatchOp(
  Operations: Seq[Operation],
  schemas: Seq[Schema] = Seq(Schema.PatchOp),
) extends RootModel:
  def applyTo(defaultSchema: Schema)(json: Json): Either[String, Json] =
    Operations.foldLeft[Either[String, Json]](Right(json))((acc, op) => acc.flatMap(op.applyTo(defaultSchema)))

object PatchOp:
  private type EitherString[+A] = Either[String, A]

  sealed trait OperationType:
    private[PatchOp] def execute(on: Json, context: OperationContext): Either[String, Json]

  object OperationType:
    case object Add extends OperationType:
      private[PatchOp] def execute(on: Json, context: OperationContext): Either[String, Json] = context.path match
        case None =>
          addIt(root)(on, context.value)
        case Some(ap @ AttributePath(_, _, None)) =>
          val jsonPath = ap.basePath(context.defaultSchema)
          if jsonPath.json.isEmpty(on) then addMissing(on, ap, context.value, context.defaultSchema)
          else addIt(jsonPath)(on, context.value)
        case Some(ap @ AttributePath(_, _, Some(subattr))) =>
          val jsonPath = ap.basePath(context.defaultSchema)
          if jsonPath.json.isEmpty(on) then
            addMissing(on, ap, Json.obj(subattr -> context.value), context.defaultSchema)
          else
            jsonPath.json.modifyA[EitherString](_.asObject
              .toRight("adding a sub attribute is only supported on complex values")
              .map(o => o.add(subattr, context.value))
              .map(Json.fromJsonObject))(on)
        case Some(FilteredAttributePath(_, _, _, _)) =>
          Left("add with filter is not supported")

      private def addIt(jsonPath: JsonPath)(on: Json, value: Json): Either[String, Json] =
        jsonPath.json.modifyA[EitherString] { json =>
          json.fold(
            jsonNull = Right(value),
            jsonBoolean = _ => Right(value),
            jsonNumber = _ => Right(value),
            jsonString = _ => Right(value),
            jsonObject = obj =>
              value.asObject.map(_.toIterable.foldLeft(obj)((acc, v) => acc.add(v._1, v._2)))
                .map(Json.fromJsonObject)
                .map(Right.apply)
                .getOrElse(Left(s"not a complex object ${jsonPath.toString}")),
            jsonArray = array => {
              val updated = value.asArray.map(array.++).getOrElse {
                if value.isNull then array
                else array.appended(value)
              }
              Right(Json.fromValues(updated))
            },
          )
        }(on)
    end Add

    case object Remove extends OperationType:
      private[PatchOp] def execute(on: Json, context: OperationContext): Either[String, Json] = (context.path match
        case None => Left("no target")
        case Some(ap @ AttributePath(_, _, None)) =>
          if context.value.isNull then Right(ap.basePath(context.defaultSchema).json.modify(_ => Json.Null)(on))
          else
            removeFiltered(
              ap.basePath(context.defaultSchema),
              v => matchesPatchElement(v, context.value),
            )(on)
        case Some(ap @ AttributePath(_, _, Some(sub))) =>
          if context.value.isNull then removeOnSub(ap.basePath(context.defaultSchema), sub, _ => true)(on)
          else
            removeOnSub(
              ap.basePath(context.defaultSchema),
              sub,
              v => matchesPatchElement(v, context.value),
            )(on)
        case Some(ap @ FilteredAttributePath(_, filter, _, None)) =>
          removeFiltered(ap.basePath(context.defaultSchema), filter.evaluate(_, context.defaultSchema))(on)
        case Some(ap @ FilteredAttributePath(_, filter, _, Some(sub))) =>
          removeOnSub(ap.basePath(context.defaultSchema), sub, filter.evaluate(_, context.defaultSchema))(on)
      ).map(_.dropNullValues)

      private def removeFiltered(jsonPath: JsonPath, filter: Json => Boolean)(on: Json): Either[String, Json] =
        jsonPath.json.modifyA[EitherString](_.fold(
          jsonNull = Right(Json.Null),
          jsonBoolean = _ => Left("filtered removal on boolean type is illegal"),
          jsonNumber = _ => Left("filtered removal on number type is illegal"),
          jsonString = _ => Left("filtered removal on string type is illegal"),
          jsonObject = _ => Left("filtered removal on object type is illegal"),
          jsonArray = arr => Right(Json.fromValues(arr.filterNot(filter))),
        ))(on)

      private def removeOnSub(
        jsonPath: JsonPath,
        sub: String,
        filter: Json => Boolean,
      )(on: Json): Either[String, Json] =
        jsonPath.json.modifyA[EitherString](_.fold(
          jsonNull = Right(Json.Null),
          jsonBoolean = _ => Left("expected complex object but was boolean"),
          jsonNumber = _ => Left("expected complex object but was number"),
          jsonString = _ => Left("expected complex object but was string"),
          jsonObject = obj => Right(Json.fromJsonObject(obj.remove(sub))),
          jsonArray = arr =>
            arr.traverse[EitherString, Json] { el =>
              if filter(el) then
                el.asObject.map(_.remove(sub)).map(Json.fromJsonObject).toRight("expected complex object")
              else Right(el)
            }.map(Json.fromValues),
        ))(on)
    end Remove

    case object Replace extends OperationType:
      private[PatchOp] def execute(on: Json, context: OperationContext): Either[String, Json] = context.path match
        case None =>
          context.value.asObject match
            case Some(obj) =>
              obj.toList.foldLeft[Either[String, Json]](Right(on)) { case (acc, (key, v)) =>
                acc.flatMap { current =>
                  Filter.parseAttributeSelector(key) match
                    case Right(sel) =>
                      Operation(Replace, Some(sel), Some(v)).applyTo(context.defaultSchema)(current)
                    case Left(_) =>
                      Right(current.deepMerge(Json.obj(key -> v)))
                }
              }
            case None =>
              Right(root.json.modify(_.deepMerge(context.value))(on))
        case Some(ap @ AttributePath(_, _, None)) =>
          val jsonPath = ap.basePath(context.defaultSchema)
          if jsonPath.json.isEmpty(on) then addMissing(on, ap, context.value, context.defaultSchema)
          else Right(jsonPath.json.modify(_ => context.value)(on))
        case Some(ap @ AttributePath(_, _, Some(sub))) =>
          val jsonPath = ap.basePath(context.defaultSchema)
          if jsonPath.json.isEmpty(on) then addMissing(on, ap, Json.obj(sub -> context.value), context.defaultSchema)
          else replaceOnSub(jsonPath, sub)(on, context.value)
        case Some(ap @ FilteredAttributePath(_, filter, _, None)) =>
          replaceOnBaseWithFilter(ap, filter, context)(on, context.value)
        case Some(ap @ FilteredAttributePath(_, filter, _, Some(sub))) =>
          replaceOnSubWithFilter(ap, filter, sub, context)(on, context.value)

      private def replaceOnBaseWithFilter(
        ap: FilteredAttributePath,
        filter: Filter,
        context: OperationContext,
      )(on: Json, value: Json): Either[String, Json] = {
        val jsonPath = ap.basePath(context.defaultSchema)
        if jsonPath.json.isEmpty(on) then
          elementFromFilter(filter, Map.empty, Some(value)).flatMap(el =>
            addMissing(on, asAttributePath(ap), Json.arr(el), context.defaultSchema)
          )
        else
          jsonPath.json.modifyA[EitherString] { json =>
            json.asArray.toRight("filter only supported on array values").flatMap { arr =>
              if arr.exists(filter.evaluate(_, context.defaultSchema)) then
                Right(Json.fromValues(arr.map(e => if filter.evaluate(e, context.defaultSchema) then value else e)))
              else
                elementFromFilter(filter, Map.empty, Some(value)).map(el => Json.fromValues(arr :+ el))
            }
          }(on)
      }

      private def replaceOnSub(jsonPath: JsonPath, sub: String)(on: Json, value: Json): Either[String, Json] =
        jsonPath.json.modifyA[EitherString] { json =>
          json.fold(
            jsonNull = Right(Json.obj(sub -> value)),
            jsonBoolean = _ => Left("expected complex object but was boolean"),
            jsonNumber = _ => Left("expected complex object but was number"),
            jsonString = _ => Left("expected complex object but was string"),
            jsonObject = obj => Right(Json.fromJsonObject(obj.add(sub, value))),
            jsonArray = _ => Right(root.each.selectDynamic(sub).json.modify(_ => value)(json)),
          )
        }(on)

      private def replaceOnSubWithFilter(
        ap: FilteredAttributePath,
        filter: Filter,
        sub: String,
        context: OperationContext,
      )(on: Json, value: Json): Either[String, Json] = {
        def update(element: Json): Either[String, Json] =
          element.asObject.map(_.add(sub, value))
            .map(Json.fromJsonObject)
            .map(Right.apply)
            .getOrElse(Left("sub attribute only supported on complex object"))

        val jsonPath = ap.basePath(context.defaultSchema)
        if jsonPath.json.isEmpty(on) then
          elementFromFilter(filter, Map(sub -> value), None).flatMap(el =>
            addMissing(on, asAttributePath(ap), Json.arr(el), context.defaultSchema)
          )
        else
          jsonPath.json.modifyA[EitherString] { json =>
            json.asArray.toRight("filter only supported on array values").flatMap { arr =>
              if arr.exists(filter.evaluate(_, context.defaultSchema)) then
                arr.traverse(e => if filter.evaluate(e, context.defaultSchema) then update(e) else Right(e))
                  .map(Json.fromValues)
              else
                elementFromFilter(filter, Map(sub -> value), None).map(el => Json.fromValues(arr :+ el))
            }
          }(on)
      }

      private def asAttributePath(ap: FilteredAttributePath): AttributePath =
        AttributePath(ap.name, ap.schema, None)
    end Replace

    private def addMissing(on: Json, ap: AttributePath, value: Json, defaultSchema: Schema): Either[String, Json] =
      on.asObject.toRight("entity must be an object").map { obj =>
        ap.schema.filter(_ != defaultSchema) match
          case Some(sch) =>
            val ext = obj(sch.asString).flatMap(_.asObject).getOrElse(JsonObject.empty)
            Json.fromJsonObject(obj.add(sch.asString, Json.fromJsonObject(ext.add(ap.name, value))))
          case None =>
            Json.fromJsonObject(obj.add(ap.name, value))
      }

    private def elementFromFilter(
      filter: Filter,
      extra: Map[String, Json],
      whole: Option[Json],
    ): Either[String, Json] =
      whole.flatMap(_.asObject).map(o => Json.fromJsonObject(o.deepMerge(JsonObject.fromIterable(extra))))
        .orElse(equalities(filter).map(fields => Json.fromFields(fields ++ extra)))
        .orElse(whole)
        .orElse(Option.when(extra.nonEmpty)(Json.fromFields(extra)))
        .toRight("filter yielded no match and cannot be treated as add")

    private def equalities(filter: Filter): Option[Map[String, Json]] = filter match
      case Comparison.Equal(AttributePath(name, _, None), StringValue(v))  => Some(Map(name -> Json.fromString(v)))
      case Comparison.Equal(AttributePath(name, _, None), BooleanValue(v)) => Some(Map(name -> Json.fromBoolean(v)))
      case Comparison.Equal(AttributePath(name, _, None), NumberValue(v))  =>
        Some(Map(name -> Json.fromDoubleOrNull(v)))
      case And(a, b) =>
        for
          x <- equalities(a)
          y <- equalities(b)
        yield x ++ y
      case _ => None

    private def matchesPatchElement(element: Json, patchValue: Json): Boolean =
      patchValue.asArray match
        case Some(arr) => arr.exists(matchesOne(element, _))
        case None      => matchesOne(element, patchValue)

    private def matchesOne(element: Json, patch: Json): Boolean =
      valueId(patch) match
        case Some(id) => valueId(element).contains(id)
        case None     => element == patch

    private def valueId(json: Json): Option[String] =
      json.asObject.flatMap(_("value")).flatMap(_.asString).orElse(json.asString)
  end OperationType

  private case class OperationContext(
    path: Option[AttributeSelector],
    pathRendered: String,
    value: Json,
    defaultSchema: Schema,
  )

  case class Operation(op: OperationType, path: Option[AttributeSelector], value: Option[Json]):
    def applyTo(defaultSchema: Schema)(json: Json): Either[String, Json] =
      val path = relocateManagerPath(defaultSchema, this.path)
      for
        coerced <- coerceBooleans(path, value.getOrElse(Json.Null))
        normalized = normalizeManager(path, coerced)
        context = OperationContext(
          path = path,
          defaultSchema = defaultSchema,
          value = normalized,
          pathRendered = path.map(_.render).getOrElse("/"),
        )
        result <-
          if isManager(path) && normalized.isNull && op != OperationType.Remove then
            OperationType.Remove.execute(
              json,
              context.copy(value = Json.Null),
            )
          else op.execute(json, context)
      yield
        if isManager(path) then result.mapObject(_.remove("manager"))
        else result
  end Operation

  private def isBooleanAttribute(path: AttributeSelector): Boolean =
    val names = path.subAttribute.toSeq :+ path.name
    names.exists(n => n.equalsIgnoreCase("active") || n.equalsIgnoreCase("primary"))

  private def coerceBool(value: Json): Either[String, Json] =
    value.asBoolean.map(Json.fromBoolean).map(Right.apply)
      .orElse(value.asString.map {
        case s if s.equalsIgnoreCase("true")  => Right(Json.fromBoolean(true))
        case s if s.equalsIgnoreCase("false") => Right(Json.fromBoolean(false))
        case other                            => Left(s"invalidValue: '$other' is not a boolean")
      })
      .getOrElse(Right(value))

  private def coerceBooleans(path: Option[AttributeSelector], value: Json): Either[String, Json] =
    path match
      case Some(p) if isBooleanAttribute(p) => coerceBool(value)
      case None =>
        value.asObject match
          case Some(obj) =>
            obj.toList.traverse { case (k, v) =>
              val name = k.split('.').lastOption.getOrElse(k)
              if name.equalsIgnoreCase("active") || name.equalsIgnoreCase("primary") then
                coerceBool(v).map(k -> _)
              else Right(k -> v)
            }.map(kvs => Json.fromFields(kvs))
          case None => Right(value)
      case _ => Right(value)

  private def isManager(path: Option[AttributeSelector]): Boolean =
    path.exists(p => p.name.equalsIgnoreCase("manager") && p.subAttribute.isEmpty)

  private def relocateManagerPath(
    defaultSchema: Schema,
    path: Option[AttributeSelector],
  ): Option[AttributeSelector] =
    if defaultSchema != Schema.User then path
    else
      path.map {
        case ap: AttributePath if ap.name.equalsIgnoreCase("manager") =>
          ap.copy(schema = Some(Schema.EnterpriseUser))
        case ap: FilteredAttributePath if ap.name.equalsIgnoreCase("manager") =>
          ap.copy(schema = Some(Schema.EnterpriseUser))
        case other => other
      }

  private def normalizeManager(path: Option[AttributeSelector], value: Json): Json =
    if !isManager(path) then value
    else if value.isNull || value.asString.contains("") then Json.Null
    else
      value.asString.map(id => Json.obj("value" -> Json.fromString(id)))
        .orElse(value.asArray.flatMap(_.headOption).map(el => normalizeManager(path, el)))
        .orElse(value.asObject.map { obj =>
          obj("value").flatMap(_.asString) match
            case Some("") => Json.Null
            case _ =>
              Json.fromJsonObject(obj.filter {
                case ("$ref", v) if v.isNull => false
                case _                       => true
              })
        })
        .getOrElse(value)
end PatchOp
