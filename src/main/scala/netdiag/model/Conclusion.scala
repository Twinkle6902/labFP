package netdiag.model

enum ConclusionKind:
  case Healthy
  case NoInterfaceConfigured
  case GatewayUnavailable
  case NoInternetAccess
  case PossibleDnsProblem
  case PossibleSiteProblem
  case UnstableConnection
  case Unknown

  def label: String = this match
    case Healthy               => "healthy"
    case NoInterfaceConfigured => "no-interface"
    case GatewayUnavailable    => "gateway-down"
    case NoInternetAccess      => "no-internet"
    case PossibleDnsProblem    => "dns-problem"
    case PossibleSiteProblem   => "site-problem"
    case UnstableConnection    => "unstable-connection"
    case Unknown               => "unknown"

case class Conclusion(
    kind: ConclusionKind,
    title: String,
    details: List[String],
    recommendations: List[String]
):
  def label: String = kind.label

  def describe: List[String] =
    val head = List(s"Предполагаемая проблема: $title", "", "Признаки:")
    val body = details.map(line => s"  - $line")
    val tail =
      if recommendations.isEmpty then List.empty
      else List("", "Рекомендации:") ++ recommendations.map(line => s"  - $line")
    head ++ body ++ tail
