# R/suggestions.R
# Intervention suggestions by journey stage and stakeholder.
# Source this file (or copy SUGGESTIONS + suggestions_for) into any BSM app
# that shares the same journey/stakeholder structure.
#
# Structure:
#   SUGGESTIONS[[journey_id]]$title          — short display title
#   SUGGESTIONS[[journey_id]]$cross_cutting  — synthesis statement
#   SUGGESTIONS[[journey_id]]$by_stakeholder[[actor]]$emphasis — strategic framing
#   SUGGESTIONS[[journey_id]]$by_stakeholder[[actor]]$items    — character vector of actions
#
# Usage:
#   sug <- suggestions_for("Taking Action")
#   sug$by_stakeholder[["CSO"]]$items

SUGGESTIONS <- list(
  "Receive Information" = list(
    title = "Improving how citizens receive civic information",
    cross_cutting = paste("Trust reform is framed as both a regulatory problem (control misinformation)",
                          "and a structural communication problem (strengthen official channels, build civic literacy)."),
    by_stakeholder = list(
      "Citizen" = list(emphasis = "Strengthen what's already trusted and accessible",
        items = c("Push for stricter regulation of misinformation through existing cybercrime laws",
                  "Ask for official communication through verified government channels",
                  "Demand timely and transparent announcements — avoid last-minute politicization",
                  "Use decentralized multi-channel communication — barazas, radio, social media, print")),
      "CSO" = list(emphasis = "Institutional reform and coordination, not just messaging",
        items = c("Coordinate messaging across organizations to avoid contradictory civic content",
                  "Push government to create clear trickle-down communication systems",
                  "Invest in professionalization of information handling",
                  "Train ward administrators as information relays")),
      "Policy maker" = list(emphasis = "Formalize channels while recognizing what drives public anger",
        items = c("Build formal online platforms (official handles, verified pages, Twitter Spaces)",
                  "Use structured dissemination — press conferences, webinars, official briefings",
                  "Recognize digital agitation as a signal that the formal channel has failed")),
      "Media professional" = list(emphasis = "Professional gatekeeping is the trust mechanism",
        items = c("Verify before publishing — even for breaking stories",
                  "Highlight unresolved issues repeatedly until they're addressed",
                  "Fact-check social media claims before amplifying")),
      "Religious leader" = list(emphasis = "Authority-linked verification and moral responsibility",
        items = c("Encourage members to rely on official organs as primary sources",
                  "Host face-to-face government-community interfaces in faith spaces",
                  "Extend awareness work beyond religious institutions"))
    )
  ),
  "Sharing Information" = list(
    title = "Improving how civic information is shared",
    cross_cutting = paste("Sharing is where engagement scales or fragments. Three forces shape it:",
                          "trust in the source, the reach of the channel, and the capacity to package",
                          "information in usable form."),
    by_stakeholder = list(
      "Citizen" = list(emphasis = "Verify, then share through trusted local structures",
        items = c("Share through chiefs, elders, Nyumba-Kumi, and barazas before broadcasting",
                  "Strengthen community group platforms (especially WhatsApp)",
                  "Demand government communicate directly and publicly, not just through intermediaries",
                  "Build civic education so citizens can act correctly on what's shared")),
      "CSO" = list(emphasis = "Ground-truth, package, resource",
        items = c("Verify by visiting sites before amplifying — protect credibility",
                  "Use structured tools: newsletters, submissions, public forums",
                  "Mobilize funding specifically for dissemination (media buys, field reach)",
                  "Demand transparency so advocacy has documentation behind it")),
      "Media professional" = list(emphasis = "Independence, training, and interactivity",
        items = c("Protect editorial independence from political capture",
                  "Time civic reporting to align with decision windows (budget cycles, public participation)",
                  "Improve packaging — local language, simple framing",
                  "Increase interactive programming so community voices are visible")),
      "Social media" = list(emphasis = "Skills, protection, and structured content",
        items = c("Build training and structured platforms for meaningful civic reporting",
                  "Push for security protections and clear policy to prevent intimidation",
                  "Partner with government on funded, planned civic information content")),
      "Religious leader" = list(emphasis = "Civic literacy plus legitimacy",
        items = c("Train congregants on their rights so they can speak confidently",
                  "Build capacity and secure resources to disseminate civic information",
                  "Use local representation in leadership to improve credibility and reach"))
    )
  ),
  "Taking Action" = list(
    title = "Enabling citizens to take action",
    cross_cutting = paste("Action depends on lowering cost and friction, converting participation into",
                          "visible results, and enabling action through both capability and authority."),
    by_stakeholder = list(
      "Citizen" = list(emphasis = "Lower the cost, make the result visible",
        items = c("Use civic education as the 'spark' that translates concern into action",
                  "Hold regular, well-designed community meetings with the actual decision actors present",
                  "Reduce the cost of participation through transport support and better timing",
                  "Demand fast, visible government response — it sustains the next round of action",
                  "Set up clear reporting channels with direct contacts for urgent issues")),
      "CSO" = list(emphasis = "Capacity + enabling environment",
        items = c("Secure funding to move from awareness to follow-through action",
                  "Push for stronger government service delivery and an 'open door' posture",
                  "Use the legal and institutional enabling environment (PBO Act, oversight bodies)",
                  "Coordinate across CSOs — reduce competition, increase collective leverage",
                  "Build capacity: legal minds, documentation skills, peer learning")),
      "Policy maker" = list(emphasis = "Governance design and visible commitment",
        items = c("Establish national mandate and oversight for regional civic dialogues",
                  "Build accountability and transparency frameworks with teeth",
                  "Enable peer learning among government officials from neighboring wards")),
      "Local Govt official" = list(emphasis = "Operations: tools, budget, clear authority, proximity",
        items = c("Equip and resource local administrators (vehicles, budgets, mobility)",
                  "Clarify authority and command structures so enforcement isn't ambiguous",
                  "Push decision-making to the lowest level that can act",
                  "Improve government-to-community communication and integrity")),
      "Religious leader" = list(emphasis = "Shared responsibility and civic maturity",
        items = c("Frame action as collective responsibility — communities and government together",
                  "Improve devolution and service decentralization",
                  "Build civic literacy so communities make demands that institutions can actually meet")),
      "Media professional" = list(emphasis = "Access, independence, interactivity",
        items = c("Defend media independence as a precondition for civic action support",
                  "Be available and responsive — act as a bridge to action",
                  "Build interactive programming that converts concern into participation"))
    )
  ),
  "Respond to Civic Action" = list(
    title = "Improving government response to civic action",
    cross_cutting = paste("Response hinges on four drivers: speed (timely action), completion (visible delivery),",
                          "transparency (corruption-free processes), and proximity with feedback (accessible institutions)."),
    by_stakeholder = list(
      "Citizen" = list(emphasis = "Demand visible delivery and clear feedback",
        items = c("Insist on timely, immediate government response as the primary expectation",
                  "Demand visible completion of agreed projects and services",
                  "Demand transparent processes and anti-corruption enforcement",
                  "Push for clear, accessible feedback mechanisms with structured timelines")),
      "CSO" = list(emphasis = "Implementation and coordination",
        items = c("Move policy from paper to practice — track implementation, not promises",
                  "Strengthen feedback and escalation mechanisms",
                  "Build trust through integrity and clear role boundaries",
                  "Create coordination structures across CSOs")),
      "Policy maker" = list(emphasis = "Governance design and fiscal alignment",
        items = c("Increase resource allocation at regional and county level",
                  "Build continuous feedback mechanisms into policies, guidelines, SOPs",
                  "Prioritize realistic, completable commitments over symbolic ones",
                  "Include implementers in policy formulation")),
      "Local Govt official" = list(emphasis = "Last-mile administrative constraints",
        items = c("Push for operational capacity: transport, equipment, mobility budgets",
                  "Strengthen training and knowledge for administrators",
                  "Demand funding release and administrative empowerment",
                  "Establish clear jurisdiction and escalation structures")),
      "Media professional" = list(emphasis = "Accountability monitoring function",
        items = c("Pursue sustained follow-up journalism for accountability",
                  "Defend media independence from political interference",
                  "Improve the regulatory environment for emerging media houses"))
    )
  )
)

suggestions_for <- function(journey_id) {
  if (journey_id %in% names(SUGGESTIONS)) SUGGESTIONS[[journey_id]] else NULL
}
