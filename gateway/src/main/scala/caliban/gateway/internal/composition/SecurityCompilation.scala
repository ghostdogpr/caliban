package caliban.gateway.internal.composition

import caliban.Value.StringValue
import caliban.gateway._
import caliban.gateway.internal.composition.ComposedGraph._
import caliban.gateway.internal.composition.DirectiveComposition.{ FieldCoordinate, TypeCoordinate }
import caliban.gateway.internal.composition.FederationCompilation._
import caliban.parsing.adt.{ Directive, Selection }
import caliban.schema.RootType

private[composition] object SecurityCompilation {

  def compile(subgraph: Source): List[SecurityDirectiveApplication] =
    subgraph.federationApplications.collect {
      case FederationApplication(TypeCoordinate(typeName, _), member: FederationDirective.Security, directive)      =>
        SecurityDirectiveApplication(subgraph.name, typeName, None, member, groups(directive))
      case FederationApplication(FieldCoordinate(typeName, field), member: FederationDirective.Security, directive) =>
        SecurityDirectiveApplication(subgraph.name, typeName, Some(field), member, groups(directive))
    }

  private def groups(directive: Directive): List[List[String]] =
    directive.arguments.values.toList
      .flatMap(coercedList)
      .map(coercedList(_).collect { case StringValue(value) => value })

  def diagnostics(graph: ComposedGraph): List[String] =
    hiddenDiagnostics(graph.securityApplications.filterNot(_.member == FederationDirective.Policy), graph.rootType) :::
      missingTransitiveDiagnostics(dependencies(graph), graph)

  /**
   * Selections needed to resolve a field, read from its parent for @requires,
   * or from the declaring context's type for @fromContext.
   */
  private final case class Dependency(
    source: Source,
    field: FieldCoordinate,
    context: Option[String],
    selections: List[Selection]
  ) {
    def member: FederationDirective =
      if (context.isEmpty) FederationDirective.Requires else FederationDirective.FromContext
  }

  private def dependencies(graph: ComposedGraph): List[Dependency] =
    graph.sources.flatMap { source =>
      source.requiredFieldSets.toList.map { case (field, selections) =>
        Dependency(source, field, None, selections)
      } ::: source.contexts.contextBindings.toList.flatMap { case (field, arguments) =>
        for {
          argument    <- arguments
          declaration <- source.contexts.declarations if declaration.name == argument.context
        } yield Dependency(source, field, Some(declaration.typeName), argument.selections)
      }
    }

  private def hiddenDiagnostics(
    applications: List[SecurityDirectiveApplication],
    rootType: RootType
  ): List[String] = {
    def isVisible(application: SecurityDirectiveApplication): Boolean =
      rootType.types.get(application.typeName).exists { tpe =>
        application.fieldName.forall(fieldDefinition(tpe, _).nonEmpty)
      }

    applications.filterNot(isVisible).map { application =>
      s"[${application.source}] Federation ${application.directiveName} at '${application.coordinate}' cannot be enforced because the coordinate is not client-visible."
    }
  }

  private def missingTransitiveDiagnostics(dependencies: List[Dependency], graph: ComposedGraph): List[String] = {
    def typeApplications(typeName: String): List[SecurityDirectiveApplication] =
      graph.securityAt(typeName, None, None)

    def fieldApplications(typeName: String, fieldName: String): List[SecurityDirectiveApplication] =
      graph.securityAt(typeName, Some(fieldName), None)

    // Clients select the field through one implementation at a time, which only applies its own requirements.
    dependencies.flatMap {
      case dependency @ Dependency(source, FieldCoordinate(parentType, fieldName), context, selections) =>
        graph.possibleTypesByName.get(parentType).filter(_.nonEmpty).getOrElse(Set(parentType)).toList.sorted.flatMap {
          implementation =>
            val available =
              SecurityProfile(typeApplications(implementation) ::: fieldApplications(implementation, fieldName))
            val via       = if (implementation == parentType) "" else s" (via implementation '$implementation')"

            def missing(coordinate: String, required: List[SecurityDirectiveApplication]): List[String] =
              if (available.implies(SecurityProfile(required))) Nil
              else
                s"[$source] Field '$parentType.$fieldName'$via does not specify sufficient Federation security requirements for @${dependency.member.name} dependency '$coordinate'." :: Nil

            // Field sets can select fields hidden from clients, so they resolve against the source schema, where an
            // implementation of an @interfaceObject is seen as the interface object itself.
            def visit(selections: List[Selection], sourceType: String, typeName: String): List[String] =
              selections.flatMap {
                case field: Selection.Field             =>
                  source.sourceField(sourceType, field.name).toList.flatMap { definition =>
                    val outputType = definition._type.innerType.name
                    missing(
                      s"$typeName.${field.name}",
                      fieldApplications(typeName, field.name) ::: outputType.toList.flatMap(typeApplications)
                    ) ::: outputType.toList.flatMap(name => visit(field.selectionSet.getOrElse(Nil), name, name))
                  }
                case fragment: Selection.InlineFragment =>
                  val narrowed     = fragment.typeCondition.map(_.name).filterNot(graph.acceptsRuntimeType(_, typeName))
                  val selectedType = narrowed.getOrElse(typeName)
                  missing(selectedType, typeApplications(selectedType)) :::
                    visit(fragment.selectionSet, narrowed.getOrElse(sourceType), selectedType)
                case _: Selection.FragmentSpread        => Nil
              }

            visit(selections, context.getOrElse(parentType), context.getOrElse(implementation))
        }
    }
  }

  private final case class SecurityProfile(
    authenticated: Boolean,
    scopes: List[Set[String]],
    policies: List[Set[String]]
  ) {
    def implies(required: SecurityProfile): Boolean =
      (authenticated || !required.authenticated) &&
        SecurityProfile.implies(scopes, required.scopes) &&
        SecurityProfile.implies(policies, required.policies)
  }

  private object SecurityProfile {
    def apply(applications: List[SecurityDirectiveApplication]): SecurityProfile = {
      def groups(member: FederationDirective.Security) = applications.filter(_.member == member).map(_.groups)
      SecurityProfile(
        applications.exists(application =>
          application.member == FederationDirective.Authenticated || application.member == FederationDirective.RequiresScopes
        ),
        SecurityDirectiveApplication.conjunction(groups(FederationDirective.RequiresScopes)),
        SecurityDirectiveApplication.conjunction(groups(FederationDirective.Policy))
      )
    }

    private def implies(actual: List[Set[String]], required: List[Set[String]]): Boolean =
      actual.forall(value => required.exists(_.subsetOf(value)))
  }

}
