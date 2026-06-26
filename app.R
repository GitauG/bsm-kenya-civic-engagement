# app.R — Behavioral Systems Map: Kenya Civic Engagement Decision Support
# Single-file version for Hugging Face / simple deployment.
# All modules (globals, data, UI, server) are combined here.

# ============================================================
# 1. PACKAGES
# ============================================================
suppressPackageStartupMessages({
  library(shiny)
  library(visNetwork)
  library(dplyr)
  library(readr)
  library(tibble)
  library(purrr)
  library(scales)
  library(htmltools)
})

has_igraph <- requireNamespace("igraph", quietly = TRUE)

`%||%` <- function(a, b) if (!is.null(a) && !is.na(a)) a else b

# ============================================================
# 2. GLOBALS — colours, journeys, stakeholders
# ============================================================
PALETTE <- list(
  bg            = "#FAF7F2",
  surface       = "#FFFFFF",
  border        = "#E5DFD3",
  text_primary  = "#1E2A3A",
  text_muted    = "#5A6273",
  text_subtle   = "#8B92A1",
  lever         = "#2D7A4F",
  lever_light   = "#D6E9DD",
  barrier       = "#B7472A",
  barrier_light = "#F2DCD3",
  loop          = "#6B4FA5",
  loop_light    = "#E1D9F1",
  accent        = "#C9982B",
  influence     = "#3B5478",
  behavior      = "#7C4A6E"
)

STAKEHOLDERS <- list(
  list(id = "CSO",                 label = "Civil society organization", icon = "🏗️"),
  list(id = "Policy maker",        label = "Policymaker",                icon = "🏛️"),
  list(id = "Media professional",  label = "Media professional",         icon = "📰"),
  list(id = "Local Govt official", label = "Local government official",  icon = "🏘️"),
  list(id = "Religious leader",    label = "Religious leader",           icon = "⛪"),
  list(id = "Social media",        label = "Social media influencer",    icon = "📱"),
  list(id = "Citizen",             label = "Citizen / community member", icon = "👤")
)

JOURNEYS <- list(
  list(id = "Receive Information",     label = "Receive information", icon = "📥",
       short = "How citizens get civic information"),
  list(id = "Sharing Information",     label = "Share information",   icon = "📤",
       short = "How information spreads through networks"),
  list(id = "Taking Action",           label = "Take action",         icon = "🎯",
       short = "What moves people from awareness to action"),
  list(id = "Respond to Civic Action", label = "Government response", icon = "🔄",
       short = "How institutions respond to civic pressure")
)

journey_ids    <- function() vapply(JOURNEYS, function(j) j$id, character(1))
journey_labels <- function() setNames(journey_ids(),
                                      vapply(JOURNEYS, function(j) paste(j$icon, j$label), character(1)))
stakeholder_ids    <- function() vapply(STAKEHOLDERS, function(s) s$id, character(1))
stakeholder_labels <- function() setNames(stakeholder_ids(),
                                          vapply(STAKEHOLDERS, function(s) paste(s$icon, s$label), character(1)))

# ============================================================
# 3. GLOSSARY
# ============================================================
GLOSSARY_FRAMEWORK <- tibble::tribble(
  ~term,                       ~plain_meaning,                                                                                                                                                                                              ~learn_more_url,
  "COM-B",                     "A behavior model that says behavior happens when three things line up: Capability (you can do it), Opportunity (your environment lets you), and Motivation (you want to). Used to diagnose what's missing.",   "https://thedecisionlab.com/reference-guide/organizational-behavior/the-com-b-model-for-behavior-change",
  "Capability",                "Whether someone has the knowledge, skills, or psychological readiness to do the behavior. E.g., knowing where to file a complaint.",                                                                            "https://thedecisionlab.com/reference-guide/organizational-behavior/the-com-b-model-for-behavior-change",
  "Opportunity",               "Whether the environment makes the behavior possible — physical (access, infrastructure) or social (norms, relationships).",                                                                                    "https://thedecisionlab.com/reference-guide/organizational-behavior/the-com-b-model-for-behavior-change",
  "Motivation",                "What drives a person to do or avoid the behavior — automatic (emotions, habits) or reflective (beliefs, values).",                                                                                              "https://thedecisionlab.com/reference-guide/organizational-behavior/the-com-b-model-for-behavior-change",
  "SEM",                       "Social-ecological model: a way of seeing influences as nested layers — individual, social, institutional, structural. Helps you choose where to intervene.",                                                  "https://www.couragetoact.ca/blog/socioecological-model",
  "Lever",                     "An influence that *enables* a civic behavior. Strengthening levers makes the behavior more likely.",                                                                                                          NA,
  "Barrier",                   "An influence that *blocks* a civic behavior. Removing barriers makes the behavior more likely.",                                                                                                              NA,
  "Feedback loop",             "When the result of a behavior loops back to either reinforce or undermine the original cause. A negative response from government leading to disengagement, which leads to even less response, is a loop.", NA,
  "Reinforcing loop",          "A loop where each turn strengthens itself — a spiral, either up (good) or down (bad).",                                                                                                                       "https://thesystemsthinker.com/causal-loop-construction-the-basics/",
  "Tipping point",             "The moment in a civic journey where one factor decides whether engagement continues or breaks down. E.g., trust in the source decides whether information gets shared.",                                     NA,
  "Trust and Credibility",     "How much citizens believe what they hear and who is telling them. Covers trust in leaders, channels, and information sources.",                                                                                NA,
  "Information system",        "The channels and infrastructure through which information moves — radio, social media, barazas, official portals.",                                                                                            NA,
  "Institutional systems",     "Formal rules, mandates, procedures, and bodies — how government and other institutions are structured to operate.",                                                                                            NA,
  "Capability and Knowledge",  "What citizens, CSOs, and officials know how to do — civic processes, technical understanding, advocacy skills.",                                                                                                NA,
  "Social Norms and Networks", "Shared expectations within a community about what's normal or acceptable, and the relationships through which those expectations travel.",                                                                    NA,
  "Issue salience",            "How urgent and relevant an issue feels to a person. High-salience issues override fear and inertia.",                                                                                                          NA
)

# Codebook: all influence drivers, behaviors, and sub-domains from Raw_Coding definitions
CODEBOOK_TERMS <- tibble::tribble(
  ~category, ~term, ~definition,
  "Core concepts", "Civic engagement",  "The overarching internal state of interest, motivation, and knowledge regarding community issues.",
  "Core concepts", "Civic participation", "The behavioral, hands-on action of getting involved in civic life.",
  "Core concepts", "Behavior",          "What actors actually do — the action being shaped by influences.",
  "Core concepts", "Influence",         "Why, or what drives that action — a factor that enables or constrains civic behavior.",
  "Influence drivers", "Civic knowledge & awareness", "Understanding of civic rights, responsibilities, systems, policies, and laws. Includes both having knowledge and lacking it.",
  "Influence drivers", "Technical capability",        "Digital or practical skills needed to engage civically (e.g., using internet, apps, reporting tools).",
  "Influence drivers", "Incentives & priorities",     "Rewards, motivations, or competing demands that shape whether civic action happens. Includes financial, social, political, and institutional incentives.",
  "Influence drivers", "Power dynamics",              "Distribution and exercise of formal or informal authority that enables or constrains civic engagement.",
  "Influence drivers", "Risks",                       "Negative consequences that deter civic action, including reputation damage, physical safety threats, and financial loss.",
  "Influence drivers", "Engagement formats",          "Structures and channels through which civic information is exchanged, including forums, DMs, media feedback, panel discussions, and shared digital frames.",
  "Influence drivers", "Information access constraints", "Barriers to obtaining civic information, including lack of access to government data, digital access, or physical access to information sources.",
  "Influence drivers", "Information quality",         "Characteristics of civic information that affect its usefulness, including overload, misinformation, and reliance on secondary sources.",
  "Influence drivers", "Media coverage",              "Journalistic behaviors that shape public awareness of civic issues, including reporting, dropping stories, sustained coverage, or limited coverage.",
  "Influence drivers", "Media norms",                 "Professional practices and values that guide media behavior, including agenda setting, audience feedback, editorial priorities, and production cycles.",
  "Influence drivers", "Media reach",                 "The extent and channels through which civic information spreads, including digital virality and traditional media (radio, TV, newspapers).",
  "Influence drivers", "Message framing",             "How information is presented (language, narrative, visuals, religious or social angles) and how that affects reception and action.",
  "Influence drivers", "Bureaucratic norms",          "Unwritten rules and practices within government institutions, including corruption, gatekeeping, bias, and relationship-based engagement.",
  "Influence drivers", "Bureaucratic processes",      "Formal procedures and workflows within government, including delays, paperwork, and the gap between what is provided and what is needed.",
  "Influence drivers", "Feedback & participation mechanisms", "Formal systems for citizen input, including suggestion boxes, hotlines, legal mechanisms, multi-stakeholder platforms, and their absence or underutilization.",
  "Influence drivers", "Institutional capacity",      "Resources (budget, staff, communication ability) that enable or constrain institutional response to civic engagement.",
  "Influence drivers", "Institutional roles & mandates", "Clarity and scope of institutional responsibility, including devolution, narrow mandates, and role clarity.",
  "Influence drivers", "Institutional transparency & opacity", "Openness or hiddenness of government operations, including budgets, decisions, and processes.",
  "Influence drivers", "Negative / inconsistent response", "Government responses that discourage civic engagement, including corruption, retaliation, no response, selective response, and political interference.",
  "Influence drivers", "Positive response",           "Government responses that encourage civic engagement, including issue resolution, escalation, listening, timely updates, and transparent communication.",
  "Influence drivers", "Organizational capacity",     "Resources (budget, staff, materials) available to CSOs or community groups that enable or constrain their civic work.",
  "Influence drivers", "Anger & frustration",         "Negative emotional states arising from civic issues or repeated blocked efforts that may drive or block action.",
  "Influence drivers", "Civic duty",                  "Internal, values-based sense of responsibility to engage civically, including intrinsic motivation, moral concern, professional identity, and religious accountability.",
  "Influence drivers", "Fatigue and hopelessness",    "Exhaustion or belief that civic action will not make a difference, including audience fatigue, general fatigue, hopelessness, and loss of hope.",
  "Influence drivers", "Fear",                        "Anxiety about negative consequences (safety, retaliation, loss) that deters civic action.",
  "Influence drivers", "Issue salience",              "How personally important, urgent, or relevant an issue feels, including perceived injustice, persistence of issues, and personal relevance.",
  "Influence drivers", "Access to social networks",   "Ability to reach decision-makers or information through social connections, including community embeddedness, deliberative spaces, and peer influence.",
  "Influence drivers", "Collective action norms",     "Community-level expectations about whether and how to engage civically, including positive norms (encouragement) and negative norms (discouragement).",
  "Influence drivers", "Social cohesion",             "Strength of community bonds, belonging, mutual support, and trust that enables or constrains collective civic action.",
  "Influence drivers", "Social norms",                "Shared cultural rules about appropriate behavior, including fatalistic beliefs and gender/age-based expectations.",
  "Influence drivers", "Experience-based perceptions","Trust or distrust shaped directly by past encounters, including negative past experiences and the need for tangible proof.",
  "Influence drivers", "Trust in channels & information sources", "Belief in the reliability of platforms or intermediaries that deliver civic information, including government, media, social media influencers, and general channels.",
  "Influence drivers", "Trust in government",         "Belief in the reliability, good intent, and supportiveness of government institutions and officials at various levels.",
  "Influence drivers", "Trust in leaders & intermediaries", "Belief in the reliability of community-based actors, including community members, CSOs, religious leaders, and community leaders.",
  "Influence drivers", "Trust in information",        "Belief or disbelief in the accuracy, reliability, and honesty of civic information from any source.",
  "Sub-domains", "Capability and Knowledge",          "The skills, understanding, and awareness needed to engage civically. Includes both technical abilities and civic/policy knowledge.",
  "Sub-domains", "Incentives & Power Dynamics",       "The rewards, competing priorities, authority structures, risks, and behavioral patterns that motivate or constrain civic action.",
  "Sub-domains", "Information & Communication Infrastructure & Environment", "The systems, channels, formats, and quality of information flow that enable or hinder civic engagement, including media, messaging, and access.",
  "Sub-domains", "Institutional Systems",             "The formal and informal rules, processes, capacities, and responses of government institutions that shape civic engagement outcomes.",
  "Sub-domains", "Organisational & External Context", "The resources and constraints facing CSOs, community groups, and other non-government actors that influence their civic work.",
  "Sub-domains", "Psychological and Emotional Drivers","Internal mental and emotional states (anger, duty, fatigue, fear, salience) that drive or block individual civic behavior.",
  "Sub-domains", "Social Norms and Networks",         "The influence of community relationships, collective expectations, social cohesion, and cultural rules on civic engagement.",
  "Sub-domains", "Trust and Credibility",             "Belief in the reliability, honesty, and legitimacy of information sources, institutions, leaders, and community members.",
  "SEM levels", "Cognitive (individual)",             "Factors operating at the individual level — knowledge, emotions, attitudes, and psychological states that shape personal civic behavior.",
  "SEM levels", "Social (community)",                 "Factors operating at the community level — norms, networks, peer influence, and collective dynamics that shape group behavior.",
  "SEM levels", "Structural (systemic)",              "Factors operating at the institutional or systemic level — policies, laws, governance structures, and physical infrastructure that shape the environment for civic action."
)

load_glossary_csv <- function(path = "data/glossary_constructs.csv") {
  if (!file.exists(path)) {
    message("Glossary CSV not found at ", path, " — codebook glossary unavailable.")
    return(list())
  }
  raw <- utils::read.csv(path, header = FALSE, stringsAsFactors = FALSE,
                         na.strings = c("", "NA"), fileEncoding = "UTF-8")
  raw <- raw[2:nrow(raw), , drop = FALSE]
  raw <- raw[!(is.na(raw[[1]]) & is.na(raw[[2]]) & is.na(raw[[3]])), ]
  rows <- lapply(seq_len(nrow(raw)), function(i) {
    row_id <- trimws(as.character(ifelse(is.na(raw[i, 1]), "", raw[i, 1])))
    term   <- trimws(as.character(ifelse(is.na(raw[i, 2]), "", raw[i, 2])))
    desc   <- trimws(as.character(ifelse(is.na(raw[i, 3]), "", raw[i, 3])))
    if (term == "" && desc == "") return(NULL)
    is_section <- grepl("^[A-Z]$", row_id)
    list(row_id = row_id, term = term, definition = desc, is_section = is_section)
  })
  Filter(Negate(is.null), rows)
}

GLOSSARY_CODEBOOK <- load_glossary_csv()
GLOSSARY          <- GLOSSARY_FRAMEWORK

glossary_define <- function(term) {
  if (is.null(term) || is.na(term) || term == "") return(NULL)
  match <- GLOSSARY[tolower(GLOSSARY$term) == tolower(term), ]
  if (nrow(match) == 0) return(NULL)
  list(term = match$term[1], meaning = match$plain_meaning[1], link = match$learn_more_url[1])
}

glossary_help_icon <- function(term) {
  def <- glossary_define(term)
  if (is.null(def)) return(NULL)
  tooltip <- def$meaning
  if (!is.na(def$link)) tooltip <- paste0(tooltip, " (Click to learn more.)")
  tags$a(href = if (!is.na(def$link)) def$link else "#",
         target = if (!is.na(def$link)) "_blank" else NULL,
         title  = tooltip,
         style  = paste0("color:", PALETTE$accent, ";text-decoration:none;margin-left:4px;cursor:help;font-size:11px;"),
         "ⓘ")
}

# ============================================================
# 4. NARRATIVES
# ============================================================
NARRATIVES <- list(
  "Receive Information" = list(
    headline      = "Where the civic journey starts — and where trust filters everything",
    summary       = "Experience shapes trust in sources; institutional opacity triggers active seeking; bureaucratic processes determine what reaches power.",
    story         = paste(
      "Citizens begin engaging with civic issues when they receive information — but what they do next",
      "depends almost entirely on trust. Past experiences with institutions, media, and intermediaries",
      "create a trust filter: positive experiences open citizens to new information, while negative ones",
      "create skepticism. In low-trust environments, the messenger matters more than the message itself.",
      "At the same time, when government institutions are opaque, citizens feel uncertain and frustrated —",
      "and this frustration drives them to seek information from alternative sources like media, religious",
      "leaders, and fellow citizens. However, if information stays inaccessible, frustration can tip into",
      "hopelessness. For policymakers, public pressure drives information-seeking, but what actually",
      "reaches decision-makers is shaped by bureaucratic filtering — hierarchical approval processes",
      "and political incentives determine what is passed upward, delayed, or deprioritized."
    ),
    tipping_point = paste(
      "When institutional opacity creates too much uncertainty, frustration drives citizens to alternative",
      "sources. If those also fail, frustration becomes hopelessness — and the information cycle breaks."
    ),
    causal_chain  = "Past experiences → Trust → Seeking + Receiving information → Trust (loop)",
    key_insight   = paste(
      "Transparency is both an informational and emotional stabilizer in the system.",
      "Lack of transparency does not just withhold facts — it generates the frustration that",
      "either activates or eventually destroys civic engagement."
    ),
    what_breaks   = c(
      "Institutional opacity: when government withholds information, citizens lose confidence in official channels",
      "Bureaucratic filtering: hierarchical approval processes delay or distort what reaches policymakers",
      "Access constraints: physical and digital exclusion prevents poorer, rural, and older citizens from receiving information at all",
      "Past negative experiences: repeated disappointments create a skepticism that new information cannot easily overcome"
    ),
    what_helps    = c(
      "Trusted community channels — vernacular radio, religious leaders, local elders — are believed because they are embedded in the community",
      "Transparency laws and accountability mechanisms that make government information a right, not a favor",
      "Civic knowledge: citizens who understand their rights are better equipped to seek and evaluate information",
      "Community embeddedness of local leaders who relay information both ways between citizens and government"
    )
  ),
  "Sharing Information" = list(
    headline      = "Where awareness scales — or gets suppressed",
    summary       = "Information is shared when trusted and emotional; intermediaries amplify it; fear suppresses it unless overridden by peers and anger.",
    story         = paste(
      "Information sharing is not automatic — every actor decides what is safe, relevant, or strategic to share",
      "before passing it on. This selective judgment is shaped by trust in the source, perceived personal or",
      "political risk, and emotional resonance. Key intermediaries — CSOs, media houses, religious leaders,",
      "local leaders — play a critical role by translating complex information into forms that fit audience",
      "values and norms. When information is credible and emotionally resonant, it spreads through",
      "interpersonal networks, media, barazas, and social media, creating diffusion loops. But fear of",
      "retaliation, surveillance, or social sanctions causes self-censorship. This suppression effect can be",
      "overridden when peer effects create safety in numbers, or when anger and frustration outweigh",
      "perceived risk. In Kenya, the constitution formally requires government to share public information,",
      "but weak institutional capacity and political interference mean that what is actually shared is",
      "often delayed, incomplete, or strategically filtered."
    ),
    tipping_point = paste(
      "Fear suppresses sharing — but anger and peer effects can override it.",
      "The critical moment is when collective frustration becomes strong enough to reduce individual risk aversion."
    ),
    causal_chain  = "Receiving information → Prioritizing → Translating & framing → Sharing (all actors)",
    key_insight   = paste(
      "Information spreads when it is trusted, emotionally resonant, and socially safe to share.",
      "Message framing alone is not enough — the environment of perceived risk determines whether",
      "even well-framed information reaches the people who need it."
    ),
    what_breaks   = c(
      "Fear: concerns about arrest, surveillance, or social stigma suppress sharing even among directly affected citizens",
      "Institutional capacity gaps: limited data systems and slow bureaucratic processes fragment official information dissemination",
      "Political interference: sensitive information is withheld or distorted when it conflicts with political interests",
      "Media norms driven by audience metrics rather than civic importance"
    ),
    what_helps    = c(
      "Peer effects: when enough people are sharing, safety in numbers reduces individual fear",
      "Anger and frustration: strong emotional responses override risk aversion and motivate expression",
      "Trusted intermediaries who can translate and contextualize information for their communities",
      "Legal protections and visible accountability for those who face retaliation for sharing"
    )
  ),
  "Taking Action" = list(
    headline      = "Where awareness becomes participation — or tips into withdrawal",
    summary       = "People act when anger outweighs fear, and when peers, norms, collective efficacy, and government responses make participation feel worthwhile.",
    story         = paste(
      "Civic action emerges when anger and frustration over unmet needs become widely shared, generating",
      "public pressure that makes an issue visible and urgent. However, participation is constrained by fear",
      "rooted in past experiences of backlash, surveillance, or reputational damage. When anger and",
      "frustration become stronger than perceived risk, they override fear and trigger action — from",
      "reporting to mobilization to protest. Beyond emotions, social cohesion and collective efficacy matter",
      "enormously: when citizens observe peers, local leaders, and trusted networks participating,",
      "civic participation becomes normalized and motivation increases. But when restrictive social norms",
      "(including gender and age expectations) or fatalistic beliefs dominate, collective efficacy is",
      "weakened. Crucially, citizens' willingness to keep engaging depends on how government responds.",
      "Repeated non-response generates fatigue and hopelessness, reducing trust and lowering future",
      "participation. Disengagement then reduces the public pressure that would have produced a response —",
      "creating a downward spiral."
    ),
    tipping_point = paste(
      "Personal relevance + collective anger tips into action.",
      "Fatigue + hopelessness + non-response tips into withdrawal.",
      "The same emotion — anger — can either mobilize or exhaust citizens depending on whether they see results."
    ),
    causal_chain  = "Taking action → Government response → Experience perceptions → Fatigue/hopelessness → Trust → Future action",
    key_insight   = paste(
      "Information is necessary but not sufficient for civic action.",
      "What ultimately moves people from awareness to action is their level of trust in institutions",
      "and their psychological state. Improving message framing without first improving government",
      "responsiveness produces hollow engagement that collapses on contact with reality."
    ),
    what_breaks   = c(
      "Fear of retaliation: surveillance, arrest, or reputational attacks prevent citizens from escalating issues even when directly affected",
      "Fatigue and hopelessness: repeated non-response reduces motivation and normalizes disengagement",
      "Collective action norms that redirect energy toward community self-help rather than institutional accountability",
      "Cognitive overload: even well-framed messages may not cut through when citizens are overwhelmed"
    ),
    what_helps    = c(
      "Issue salience: when problems are urgent and personal, they override fear and inertia",
      "Collective efficacy: visible past wins reinforce the belief that participation produces change",
      "Peer effects: observing others act normalizes participation and creates safety in numbers",
      "Trusted intermediaries — CSOs, religious leaders, local leaders — who lower the cost and risk of acting"
    )
  ),
  "Respond to Civic Action" = list(
    headline      = "Where the loop closes — or stalls",
    summary       = "Government responds when pressure and incentives are high, but bureaucracy, weak capacity, and corruption often distort or delay action.",
    story         = paste(
      "When public pressure rises through protests, media attention, or civic mobilization, it creates",
      "institutional incentives for government to respond. Politicians and policymakers are motivated by",
      "visibility, accountability risks, and electoral consequences — they are more likely to act when issues",
      "become salient. But even when there is willingness to respond, response is shaped by internal",
      "bureaucratic processes: complex approval chains, weak coordination, and procedural delays reduce",
      "institutional capacity. Within these systems, the distribution of decision-making power can create",
      "opportunities for corruption — selective service delivery, rent-seeking, favoritism — which distorts",
      "priorities and reduces the quality of response. The structural misalignment is critical: local",
      "government officials are often the first point of contact but operate within narrow mandates and",
      "lack authority to act independently. Policymakers face fiscal constraints and conditional funding.",
      "Even acknowledged concerns are frequently addressed unevenly or deferred — not due to unwillingness,",
      "but due to systemic limitations. Citizens who experience this as unwillingness lose trust."
    ),
    tipping_point = paste(
      "Visible, completed response → restored trust → renewed engagement.",
      "Delayed or partial response → interpreted as unwillingness → fatigue → disengagement → less pressure → even less response."
    ),
    causal_chain  = "Public pressure → Institutional incentives → Government response; Bureaucratic processes → Decision-making power → Corruption → Response",
    key_insight   = paste(
      "Responsiveness is not just about willingness — it is about capacity and process design.",
      "Local officials lack authority; policymakers lack resources; both face procedural constraints.",
      "Civic concerns are addressed unevenly due to systemic limitations, not always unwillingness.",
      "Citizens cannot easily distinguish between the two — which erodes trust either way."
    ),
    what_breaks   = c(
      "Bureaucratic processes: complex approval chains, hierarchical gatekeeping, and inter-departmental delays slow or block response",
      "Corruption: discretionary decision-making without oversight creates space for preferential treatment",
      "Institutional capacity gaps: local officials lack budget, mandate, and staff to respond even when willing",
      "Decision-making power misalignment: responsibility is assigned without matching authority or resources"
    ),
    what_helps    = c(
      "Public pressure and media attention: raise the political cost of inaction and align political incentives with responsiveness",
      "Performance audits and oversight mechanisms: create accountability for named officials",
      "Streamlined bureaucratic systems: faster approval chains and clearer jurisdictions speed up execution",
      "Community-embedded local officials: responsiveness also depends on social connections with citizens reporting issues"
    )
  )
)

SYSTEM_NARRATIVE <- list(
  headline    = "The civic engagement system: trust, emotions, and broken feedback loops",
  summary     = "Trust unlocks awareness to action; framing and emotions amplify issues; collective action builds pressure; institutional responsiveness closes the loop.",
  story       = paste(
    "Civic engagement in Kenya is not blocked by apathy — it is constrained by broken feedback loops",
    "between citizens and institutions. The primary loop is: trust → engagement → responsiveness → trust.",
    "When government responds visibly to civic action, trust is restored and the cycle continues. When it",
    "doesn't, trust erodes, fatigue sets in, engagement declines, and pressure on institutions weakens —",
    "making a response even less likely. The system contains three interacting subsystems:",
    "the Information System (credibility, access, framing), the Social System (peer effects, norms,",
    "collective efficacy), and the Government System (institutional capacity, incentives, bureaucracy).",
    "Each shapes the others. Information triggers emotions in the social system. Social pressure creates",
    "incentives for the government system. Government responses are communicated back through the information",
    "system to the social system — filtered, translated, and amplified. The map below shows the full",
    "network of influences and behaviors, and which of them most often act as levers or barriers."
  ),
  key_insight = paste(
    "Structural barriers shape civic engagement by influencing how citizens emotionally experience the system.",
    "Repeated non-response, delays, and institutional opacity create fatigue, hopelessness, and distrust.",
    "The behavioural effect of these emotions is mediated by the social system: in some cases,",
    "collective action norms discourage further civic participation; in others, they redirect participation",
    "toward community self-help — strengthening local resilience but weakening pressure on institutions to act."
  ),
  conclusion  = paste(
    "The most important leverage point in this system is government responsiveness.",
    "Message framing, civic education, and CSO capacity all matter — but they are insufficient",
    "without visible institutional follow-through. Trust, once lost to repeated non-response,",
    "is the hardest thing to rebuild."
  )
)

KEY_INSIGHTS <- list(
  list(
    id       = "awareness_to_action",
    question = "What moves citizens from awareness to action?",
    icon     = "\U0001F9E0",
    headline = "Information is necessary but not sufficient — trust and psychological state are the deciding factors",
    cognitive = list(
      title = "Cognitive & emotional factors",
      subtitle = "Trust, urgency, issue salience, anger, fear, fatigue",
      points = c(
        "Information is an essential but not sufficient condition for civic action. What ultimately moves people from awareness to action is their level of trust in institutions and their psychological state.",
        "Urgency, issue salience, and emotional responses — especially anger — can trigger reactive forms of civic action, particularly when issues directly affect everyday life.",
        "Fear of retaliation, surveillance, arrest, or reputational attacks often prevents citizens from publicly sharing or escalating information, limiting collective salience and coordinated action.",
        "Despite intermediaries framing messages to make information accessible, the impact of framing may be limited due to cognitive overload."
      )
    ),
    structural = list(
      title = "Structural factors",
      subtitle = "Government non-response, delays, institutional opacity",
      points = c(
        "Repeated experiences of non-response, procedural delays, and institutional opacity reduce trust in government institutions and contribute to fatigue and hopelessness over time.",
        "As citizens increasingly feel that engagement is unlikely to lead to meaningful outcomes, participation through formal civic channels declines — some shift toward community self-help initiatives instead.",
        "The first and foremost lever is improvement in government responsiveness, accountability, and trust. Message framing alone is hollow or insufficient. Framing should be used to make issues more salient — but only after building trust."
      )
    ),
    takeaway = "Fix the feedback loop first. Government responsiveness is the foundation — not messaging."
  ),
  list(
    id       = "fear_breaks_loop",
    question = "What breaks the loop? (Citizens)",
    icon     = "⚠️",
    headline = "Fear breaks the civic engagement cycle by preventing information sharing and limiting issue salience",
    points = c(
      "Fear constrains how openly civic issues are discussed, shared, and amplified. Concerns about retaliation, surveillance, arrest, or reputational attacks make citizens and media actors more cautious about publicly engaging — even when directly affected.",
      "As a result, civic concerns often fail to gain collective salience or generate the public pressure needed to elicit government response.",
      "Fear disrupts the engagement cycle at the information-sharing stage, limiting citizens' ability to mobilize collective action.",
      "Over time, these experiences further erode trust in government institutions, reducing willingness to engage altogether."
    ),
    pathway = "Fear → suppresses sharing → limits issue salience → prevents taking action → no government response → more distrust → more fear",
    takeaway = "Reducing fear — through legal protections, safe spaces, and visible consequences for retaliation — unlocks the entire engagement cycle."
  ),
  list(
    id       = "govt_breaks_loop",
    question = "What breaks the loop? (Government)",
    icon     = "\U0001F3DB️",
    headline = "Limited and discretionary government responsiveness erodes trust, creates fatigue, and discourages civic action",
    points = c(
      "A high volume of citizen concerns relative to available capacity, combined with procedural requirements, necessitates prioritization. This introduces discretionary decision-making at multiple levels.",
      "Where accountability and oversight are weak, this discretion can be exercised unevenly — creating space for bias, preferential treatment, or corruption. Citizens may interpret delays or inaction as unwillingness, reducing their trust.",
      "Even where responsiveness is low due to structural constraints rather than unwillingness, citizens experience fatigue, hopelessness, and declining trust — which reduces their motivation to engage.",
      "Misalignment between responsibility, authority, and capacity is the structural root cause: local officials lack authority; policymakers lack resources; both face procedural constraints that slow or block execution."
    ),
    pathway = "Non-response → fatigue & hopelessness → declining trust → less civic action → less public pressure → even less response",
    takeaway = "Streamlining bureaucracy, matching authority with responsibility, and building institutional capacity are structural fixes — not just communication improvements."
  ),
  list(
    id       = "subsystems",
    question = "How do the three subsystems interact?",
    icon     = "\U0001F504",
    headline = "Information builds awareness; social networks amplify pressure; government systems determine outcomes — and all three feed back into each other",
    systems = list(
      list(
        name     = "Information System",
        color    = "#3B5478",
        elements = "Credibility, access, transparency, framing, media norms",
        role     = "Builds awareness and triggers emotions in the social system. What is visible, believed, and emotionally resonant is determined here.",
        leverage = "Transparency laws and trusted intermediaries strengthen credibility and improve access."
      ),
      list(
        name     = "Social System",
        color    = "#7C4A6E",
        elements = "Peer observation, social cohesion, social norms, collective efficacy",
        role     = "Amplifies issues through networks and creates pressure for government response. Safety in numbers and collective action norms reinforce participation.",
        leverage = "Safety in numbers and collective action norms compounded over cycles."
      ),
      list(
        name     = "Government System",
        color    = "#2D7A4F",
        elements = "Institutional capacity, legal frameworks, bureaucratic processes, decision-making power, political incentives",
        role     = "Determines whether engagement produces meaningful outcomes. Government responses are communicated back through the information system.",
        leverage = "Building capacity — staffing, data systems, streamlined approval chains — improves responsiveness."
      )
    ),
    takeaway = "Interventions targeting only one subsystem are unlikely to sustain change. Durable civic engagement requires improvements across all three."
  )
)

narrative_for <- function(journey_id) {
  if (journey_id %in% names(NARRATIVES)) NARRATIVES[[journey_id]] else NULL
}

# ============================================================
# 5. SUGGESTIONS (recommendations per stage)
# ============================================================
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

# ============================================================
# 6. DATA LOADING
# ============================================================
normalize_journey <- function(x) {
  x <- trimws(x)
  dplyr::case_when(
    grepl("Receiv",       x, ignore.case = TRUE) ~ "Receive Information",
    grepl("Shar",         x, ignore.case = TRUE) ~ "Sharing Information",
    grepl("Tak(e|ing)",   x, ignore.case = TRUE) ~ "Taking Action",
    grepl("Respond",      x, ignore.case = TRUE) ~ "Respond to Civic Action",
    grepl("Responding",   x, ignore.case = TRUE) ~ "Respond to Civic Action",
    TRUE ~ x
  )
}

normalize_actor <- function(x) {
  x <- trimws(gsub("\\s+", " ", x))
  dplyr::case_when(
    grepl("^Citizen",           x, ignore.case = TRUE) ~ "Citizen",
    grepl("^CSO|Civil Society", x, ignore.case = TRUE) ~ "CSO",
    grepl("^Policy",            x, ignore.case = TRUE) ~ "Policy maker",
    grepl("^Local",             x, ignore.case = TRUE) ~ "Local Govt official",
    grepl("^Religious",         x, ignore.case = TRUE) ~ "Religious leader",
    grepl("^Media",             x, ignore.case = TRUE) ~ "Media professional",
    grepl("^Social media",      x, ignore.case = TRUE) ~ "Social media",
    grepl("^Govern|^Govt",      x, ignore.case = TRUE) ~ "Government Official",
    TRUE ~ x
  )
}

normalize_effect <- function(x) {
  v <- suppressWarnings(as.numeric(as.character(x)))
  v[is.na(v)] <- 0
  v
}

load_matrix <- function(path = "data/main_matrix.tsv") {
  if (!file.exists(path)) stop("Matrix file not found at: ", path)
  df <- readr::read_tsv(path, show_col_types = FALSE, progress = FALSE)
  required <- c("Journey", "Actor", "Influence_Driver", "Effect_L2",
                "Mentions", "Effect_of_influence", "Description")
  missing  <- setdiff(required, names(df))
  if (length(missing)) stop("Matrix missing columns: ", paste(missing, collapse = ", "))
  df %>%
    dplyr::mutate(
      Journey        = normalize_journey(Journey),
      Actor          = normalize_actor(Actor),
      Affected_Actor = normalize_actor(Affected_Actor),
      dplyr::across(where(is.character), ~ trimws(gsub("\\s+", " ", .x))),
      Mentions       = suppressWarnings(as.numeric(Mentions)),
      Mentions       = ifelse(is.na(Mentions) | Mentions <= 0, 1, Mentions),
      Effect_raw     = normalize_effect(Effect_of_influence),
      is_feedback_row = grepl("feedback loop", Description, ignore.case = TRUE)
    ) %>%
    dplyr::filter(!is.na(Influence_Driver), Influence_Driver != "",
                  !is.na(Effect_L2), Effect_L2 != "")
}

# ============================================================
# 7. DATA PROCESSING — nodes & edges
# ============================================================
classify_effect <- function(effect_vec) {
  pos   <- sum(effect_vec == 1, na.rm = TRUE)
  neg   <- sum(effect_vec == 0, na.rm = TRUE)
  mixed <- sum(effect_vec == 2, na.rm = TRUE)
  pos_score <- pos + (mixed * 0.5)
  neg_score <- neg + (mixed * 0.5)
  if (pos_score > neg_score) list(type = "Lever",   score = pos_score / (pos_score + neg_score))
  else                        list(type = "Barrier", score = neg_score / (pos_score + neg_score))
}

build_nodes <- function(matrix_df) {
  inf_summary <- matrix_df %>%
    dplyr::filter(!is.na(Influence_Driver), Influence_Driver != "") %>%
    dplyr::group_by(name = Influence_Driver) %>%
    dplyr::summarise(mentions = sum(Mentions, na.rm = TRUE), n_rows = dplyr::n(),
                     pos_count = sum(Effect_raw == 1, na.rm = TRUE),
                     neg_count = sum(Effect_raw == 0, na.rm = TRUE),
                     mixed_count = sum(Effect_raw == 2, na.rm = TRUE),
                     effect_vec = list(Effect_raw),
                     journeys = paste(unique(Journey), collapse = " | "),
                     actors   = paste(unique(Actor),   collapse = " | "),
                     sub_domain = dplyr::first(Sub_domain),
                     com_b    = paste(unique(COM_B),    collapse = ", "),
                     sem_level = paste(unique(SEM_Level), collapse = ", "),
                     description = dplyr::first(Description[Description != ""]),
                     .groups = "drop") %>%
    dplyr::mutate(type = "Influence",
                  classification = purrr::map(effect_vec, classify_effect),
                  effect_type  = vapply(classification, function(c) c$type,  character(1)),
                  effect_score = vapply(classification, function(c) c$score, numeric(1)),
                  classification = NULL, effect_vec = NULL)

  beh_summary <- matrix_df %>%
    dplyr::filter(!is.na(Effect_L2), Effect_L2 != "") %>%
    dplyr::group_by(name = Effect_L2) %>%
    dplyr::summarise(mentions = dplyr::n(), n_rows = dplyr::n(),
                     pos_count = sum(Effect_raw == 1, na.rm = TRUE),
                     neg_count = sum(Effect_raw == 0, na.rm = TRUE),
                     mixed_count = sum(Effect_raw == 2, na.rm = TRUE),
                     effect_vec = list(Effect_raw),
                     journeys = paste(unique(Journey), collapse = " | "),
                     actors   = paste(unique(Affected_Actor), collapse = " | "),
                     sub_domain = NA_character_, com_b = NA_character_, sem_level = NA_character_,
                     description = dplyr::first(Effect_Y[Effect_Y != ""]),
                     .groups = "drop") %>%
    dplyr::mutate(type = "Behavior",
                  classification = purrr::map(effect_vec, classify_effect),
                  effect_type  = vapply(classification, function(c) c$type,  character(1)),
                  effect_score = vapply(classification, function(c) c$score, numeric(1)),
                  classification = NULL, effect_vec = NULL)

  nodes <- dplyr::bind_rows(inf_summary, beh_summary) %>%
    dplyr::distinct(name, type, .keep_all = TRUE) %>%
    dplyr::mutate(id = dplyr::row_number())

  nodes %>% dplyr::mutate(
    color.background = dplyr::case_when(
      type == "Behavior"                            ~ PALETTE$behavior,
      type == "Influence" & effect_type == "Lever"  ~ PALETTE$lever,
      TRUE                                          ~ PALETTE$barrier
    ),
    color.border = dplyr::if_else(type == "Behavior", "#5A3F60", PALETTE$text_primary),
    borderWidth  = 2,
    shape        = "box",
    size         = scales::rescale(log1p(mentions), to = c(14, 36)),
    font.size    = 13,
    font.color   = "#FFFFFF",
    shadow       = TRUE
  )
}

build_edges <- function(matrix_df, nodes) {
  inf_lookup <- nodes %>% dplyr::filter(type == "Influence") %>%
    dplyr::select(name, id) %>% tibble::deframe()
  beh_lookup <- nodes %>% dplyr::filter(type == "Behavior") %>%
    dplyr::select(name, id) %>% tibble::deframe()

  matrix_df %>%
    dplyr::filter(!is.na(Influence_Driver), Influence_Driver != "",
                  !is.na(Effect_L2), Effect_L2 != "") %>%
    dplyr::mutate(from = inf_lookup[Influence_Driver], to = beh_lookup[Effect_L2]) %>%
    dplyr::filter(!is.na(from), !is.na(to)) %>%
    dplyr::group_by(from, to) %>%
    dplyr::summarise(
      weight       = sum(Mentions, na.rm = TRUE),
      pos_count    = sum(Effect_raw == 1, na.rm = TRUE),
      neg_count    = sum(Effect_raw == 0, na.rm = TRUE),
      mixed_count  = sum(Effect_raw == 2, na.rm = TRUE),
      actor_from   = dplyr::first(Actor),
      actor_to     = dplyr::first(Affected_Actor),
      is_feedback_row = any(is_feedback_row),
      journeys     = paste(unique(Journey), collapse = " | "),
      .groups = "drop") %>%
    dplyr::mutate(
      effect_type = dplyr::case_when(
        pos_count > neg_count ~ "Lever",
        neg_count > pos_count ~ "Barrier",
        TRUE ~ "Barrier"),
      color  = "#9B9B9B",
      width  = scales::rescale(log1p(weight), to = c(1.5, 5)),
      arrows = "to",
      smooth = TRUE
    )
}

build_node_tooltips <- function(nodes, glossary = NULL) {
  glossary_lookup <- if (!is.null(glossary) && nrow(glossary) > 0)
    setNames(glossary$plain_meaning, tolower(glossary$term)) else character(0)

  wrap_style <- paste0("max-width:320px;width:320px;font-family:system-ui;font-size:13px;",
                       "color:", PALETTE$text_primary, ";",
                       "word-wrap:break-word;white-space:normal;overflow-wrap:break-word;")

  vapply(seq_len(nrow(nodes)), function(i) {
    n   <- nodes[i, ]
    def <- glossary_lookup[tolower(n$name)]
    if (is.na(def) || is.null(def) || def == "") def <- n$description
    if (is.na(def) || def == "")                 def <- "(No definition available)"
    if (nchar(def) > 280) def <- paste0(substr(def, 1, 277), "…")

    if (n$type == "Behavior") {
      paste0("<div style='", wrap_style, "padding:12px;'>",
             "<div style='display:flex;align-items:center;gap:8px;margin-bottom:8px;flex-wrap:wrap;'>",
             "<strong style='font-size:14px;line-height:1.3;'>", htmltools::htmlEscape(n$name), "</strong>",
             "<span style='background:", PALETTE$behavior, ";color:white;padding:2px 8px;border-radius:10px;font-size:11px;white-space:nowrap;'>Behavior</span>",
             "</div>",
             "<div style='color:", PALETTE$text_muted, ";line-height:1.5;margin-bottom:8px;'>", htmltools::htmlEscape(def), "</div>",
             "<div style='font-size:11px;color:", PALETTE$text_subtle, ";'>Mentioned ", n$mentions, "× in the research</div>",
             "</div>")
    } else {
      badge_color <- if (n$effect_type == "Lever") PALETTE$lever else PALETTE$barrier
      badge_label <- if (n$effect_type == "Lever") "Lever" else "Barrier"
      confidence  <- round(n$effect_score * 100)
      breakdown   <- paste0("<span style='color:", PALETTE$lever, ";font-weight:600;'>", n$pos_count, " lever</span>&thinsp;·&thinsp;",
                            "<span style='color:", PALETTE$barrier, ";font-weight:600;'>", n$neg_count, " barrier</span>&thinsp;·&thinsp;",
                            "<span style='color:", PALETTE$text_muted, ";'>", n$mixed_count, " mixed</span>")
      paste0("<div style='", wrap_style, "padding:12px;'>",
             "<div style='display:flex;align-items:flex-start;gap:8px;margin-bottom:8px;flex-wrap:wrap;'>",
             "<strong style='font-size:14px;line-height:1.3;flex:1;min-width:0;'>", htmltools::htmlEscape(n$name), "</strong>",
             "<span style='background:", badge_color, ";color:white;padding:2px 8px;border-radius:10px;font-size:11px;white-space:nowrap;flex-shrink:0;'>",
             badge_label, " (", confidence, "%)</span></div>",
             "<div style='color:", PALETTE$text_muted, ";line-height:1.5;margin-bottom:8px;'>", htmltools::htmlEscape(def), "</div>",
             "<div style='font-size:11px;color:", PALETTE$text_subtle, ";border-top:1px solid #eee;padding-top:6px;margin-top:4px;'>",
             "<div>", breakdown, "</div>",
             "<div style='margin-top:3px;'>Mentioned ", n$mentions, "× across ", n$n_rows,
             " observation", ifelse(n$n_rows == 1, "", "s"), "</div></div></div>")
    }
  }, character(1))
}

# ============================================================
# 8. FEEDBACK LOOPS
# ============================================================
NAMED_LOOPS <- list(
  list(id = "hopelessness", name = "The hopelessness spiral", type = "reinforcing",
       severity = "high", color = "#B7472A",
       description = paste("When government doesn't respond to civic action, citizens lose trust in",
                           "institutions. That lost trust leads to fatigue and hopelessness, which leads",
                           "to disengagement. Disengagement removes the pressure that would have forced",
                           "a response — so the next time, government responds even less. The loop",
                           "tightens with every cycle."),
       nodes    = c("No response", "Lack of trust in institutions", "Hopelessness", "Loss of hope"),
       breakers = c("Visible follow-through on even small commitments resets the trust signal",
                    "Structured feedback channels (so citizens know what happened to their input)",
                    "Independent media reporting that surfaces unkept promises")),
  list(id = "fear_silence", name = "The fear-silence cycle", type = "reinforcing",
       severity = "high", color = "#B7472A",
       description = paste("Fear of retaliation, surveillance, or social labeling suppresses information",
                           "sharing. With fewer people speaking, collective awareness of an issue stays",
                           "low. Low collective awareness means individuals who do speak appear isolated",
                           "and exposed — increasing the very fear that started the cycle."),
       nodes    = c("Fear", "Share information"),
       breakers = c("Safe collective spaces where information can be shared anonymously",
                    "Legal protections and visible accountability for retaliation",
                    "Trusted intermediaries (religious leaders, CSOs) who can speak on behalf of citizens")),
  list(id = "anger_action", name = "The anger-to-action loop", type = "reinforcing",
       severity = "positive", color = "#2D7A4F",
       description = paste("When fear is overridden by anger about a concrete injustice, citizens act.",
                           "If that action produces a visible result — even partial — confidence in",
                           "collective action grows, which makes the next mobilization easier. This is",
                           "the productive loop the others crowd out."),
       nodes    = c("Anger", "Tangible proof", "Civic knowledge"),
       breakers = c("(This is the loop you want to *strengthen*, not break)",
                    "Document and publicize past wins so people can see the pattern",
                    "Connect new issues to past successful actions to lower the activation cost")),
  list(id = "trust_capacity", name = "The capacity-response gap", type = "reinforcing",
       severity = "medium", color = "#B7472A",
       description = paste("Local officials face budget constraints and narrow authority. They can't",
                           "respond fully, even when willing. Citizens read incomplete response as",
                           "unwillingness, lowering trust. Lower trust means less cooperation, which",
                           "further strains the already-thin local capacity."),
       nodes    = c("Budget and resource constraints", "Narrow institutional mandates", "Lack of trust in institutions"),
       breakers = c("Transparent communication about what officials can and cannot do",
                    "Realistic devolution: matching responsibility with authority and resources",
                    "CSO-mediated dialogue that names the constraint, not the official"))
)

detect_structural_cycles <- function(nodes, edges, max_cycle_length = 6) {
  if (nrow(edges) == 0 || nrow(nodes) == 0 || !requireNamespace("igraph", quietly = TRUE)) return(list())
  g <- igraph::graph_from_data_frame(d = edges[, c("from", "to")], directed = TRUE,
                                     vertices = nodes[, c("id", "name")])
  if (is.infinite(igraph::girth(g)$girth)) return(list())
  cycles <- tryCatch(igraph::simple_cycles(g, max = max_cycle_length, mode = "out"),
                     error = function(e) list())
  lapply(cycles, function(c) igraph::V(g)$name[as.integer(c)])
}

mark_feedback_edges <- function(edges, nodes) {
  if (nrow(edges) == 0) return(edges)
  structural    <- detect_structural_cycles(nodes, edges)
  loop_node_names <- unique(unlist(structural))
  loop_node_ids   <- nodes$id[nodes$name %in% loop_node_names]
  edges %>% dplyr::mutate(is_loop = is_feedback_row | (from %in% loop_node_ids & to %in% loop_node_ids))
}

style_loop_edges <- function(edges, highlight = TRUE) {
  if (!highlight || nrow(edges) == 0) return(edges)
  edges %>% dplyr::mutate(color  = dplyr::if_else(is_loop, PALETTE$loop, color),
                          width  = dplyr::if_else(is_loop, width * 1.3, width),
                          dashes = is_loop)
}

# ============================================================
# 9. UI HELPERS
# ============================================================
labeled_input <- function(input, label_text, help_term = NULL) {
  label_html <- tags$label(label_text)
  if (!is.null(help_term)) {
    icon <- glossary_help_icon(help_term)
    if (!is.null(icon)) label_html <- tagAppendChild(label_html, icon)
  }
  div(label_html, div(style = "margin-top:6px;", input))
}

stat_card <- function(value, label) {
  div(class = "stat", div(class = "stat-value", value), div(class = "stat-label", label))
}

effect_badge <- function(effect_type, score = NULL) {
  class_name <- if (effect_type == "Lever") "badge badge-lever" else "badge badge-barrier"
  text <- effect_type
  if (!is.null(score) && !is.na(score)) text <- paste0(effect_type, " (", round(score * 100), "%)")
  span(class = class_name, text)
}

card <- function(..., class = "card", style = NULL) div(class = class, style = style, ...)

pill <- function(label, bg, fg = "#fff") {
  span(style = paste0("display:inline-block;padding:3px 11px;border-radius:20px;",
                      "font-size:11px;font-weight:700;letter-spacing:.04em;",
                      "background:", bg, ";color:", fg, ";text-transform:uppercase;"), label)
}

# ============================================================
# 10. UI
# ============================================================
build_ui <- function(nodes, edges) {
  fluidPage(
    tags$head(
      tags$link(rel = "stylesheet", type = "text/css", href = "custom.css"),
      tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
      tags$title("Behavioral Systems Map — Kenya Civic Engagement")
    ),
    div(class = "app-header",
        div(class = "title-line",
            h1("Behavioral Systems Map"),
            span(class = "subtitle", "Kenya · Civic Engagement Decision Support")),
        p(class = "tagline",
          "An interactive map of what helps and what blocks citizens, CSOs, government, ",
          "media, and religious leaders from engaging civically in Kenya. ",
          "Built for civil society practitioners.")),
    tabsetPanel(id = "main_tabs", type = "tabs", selected = "landing",
      tabPanel("Start here",      value = "landing",         ui_landing()),
      tabPanel("How to use",      value = "how_to_use",      ui_how_to_use()),
      tabPanel("Journey map",     value = "journey_map",     ui_journey_map(nodes)),
      tabPanel("Findings & insights", value = "findings",      ui_findings()),
      tabPanel("Plan an intervention",value = "plan",          ui_plan_intervention()),
      tabPanel("Glossary",        value = "glossary",        ui_glossary()),
      tabPanel("Key terms",       value = "key_terms",       ui_key_terms()),
      tabPanel("About",           value = "about",           ui_about())
    )
  )
}

ui_landing <- function() {
  div(
    div(class = "landing-hero",
        h1("How civic engagement works — and where it breaks"),
        p(class = "tagline",
          "Civic engagement in Kenya isn't blocked by apathy. It's constrained by ",
          "information weaknesses, capacity gaps, and broken feedback loops between ",
          "citizens and institutions. This map shows you exactly where, and what to do about it.")),
    div(class = "card",
        h2("The civic engagement journey"),
        p(class = "section-intro",
          "Citizens move through four stages. At each one, specific factors carry them forward — ",
          "or break the cycle. Click a stage to explore it on the map."),
        fluidRow(
          column(3, div(class = "journey-card",
                        onclick = "Shiny.setInputValue('jump_to','Receive Information',{priority:'event'});",
                        div(class = "step-number", "Step 1"), h4("📥 Receive information"),
                        p(class = "short", tags$strong("Where the journey starts."), " Trust in the source decides whether it goes further."))),
          column(3, div(class = "journey-card",
                        onclick = "Shiny.setInputValue('jump_to','Sharing Information',{priority:'event'});",
                        div(class = "step-number", "Step 2"), h4("📤 Share information"),
                        p(class = "short", tags$strong("Where awareness scales — or fractures."), " Fear and framing decide what spreads."))),
          column(3, div(class = "journey-card",
                        onclick = "Shiny.setInputValue('jump_to','Taking Action',{priority:'event'});",
                        div(class = "step-number", "Step 3"), h4("🎯 Take action"),
                        p(class = "short", tags$strong("Where awareness becomes participation."), " Or hopelessness."))),
          column(3, div(class = "journey-card",
                        onclick = "Shiny.setInputValue('jump_to','Respond to Civic Action',{priority:'event'});",
                        div(class = "step-number", "Step 4"), h4("🔄 Government response"),
                        p(class = "short", tags$strong("Where the loop closes — or stalls."))))
        )),
    div(class = "card",
        h2("How to read the map"),
        fluidRow(
          column(6, h4("Node types"),
                 div(class = "legend-block",
                     div(class = "legend-row", span(class = "swatch-rect", style = "background:var(--lever);"),
                         div(pill("Lever", "var(--lever)"), span(class = "legend-desc", "— influence that ", tags$strong("enables"), " civic engagement"))),
                     div(class = "legend-row", span(class = "swatch-rect", style = "background:var(--barrier);"),
                         div(pill("Barrier", "var(--barrier)"), span(class = "legend-desc", "— influence that ", tags$strong("blocks"), " civic engagement"))),
                     div(class = "legend-row", span(class = "swatch-rect", style = "background:var(--behavior-color);"),
                         div(pill("Behavior", "var(--behavior-color)"), span(class = "legend-desc", "— what actors ", tags$strong("actually do"))))),
                 p(class = "legend-note", "Node size reflects how often the factor was mentioned — ", tags$strong("bigger = more frequently cited."))),
          column(6, h4("Connection types"),
                 div(class = "legend-block",
                     div(class = "legend-row", span(class = "swatch-line lever-line"),   span(class = "legend-desc", tags$strong("Green arrow"), " — positive connection")),
                     div(class = "legend-row", span(class = "swatch-line barrier-line"), span(class = "legend-desc", tags$strong("Red arrow"), " — negative connection")),
                     div(class = "legend-row", span(class = "swatch-line loop-line"),    span(class = "legend-desc", tags$strong("Purple dashed"), " — feedback loop edge"))),
                 div(class = "tip-box", tags$strong("💡 Tip:"), " Hover any node for its full definition. Click to highlight its connections."))
        )),
    div(class = "card cta-strip",
        h2("Where would you like to start?"),
        fluidRow(
          column(3, div(class = "cta-card", onclick = "Shiny.setInputValue('jump_to','how_to_use',{priority:'event'});",
                        div(class = "cta-icon", "📖"), h4("Learn how to use"),
                        p(class = "short", "New here? A step-by-step guide to reading the map."))),
          column(3, div(class = "cta-card", onclick = "Shiny.setInputValue('jump_to','journey_map',{priority:'event'});",
                        div(class = "cta-icon", "🗺️"), h4("Explore the map"),
                        p(class = "short", "Filter by stage, actor, or effect type."))),
          column(3, div(class = "cta-card", onclick = "Shiny.setInputValue('jump_to','findings',{priority:'event'});",
                        div(class = "cta-icon", "🔁"), h4("Findings & insights"),
                        p(class = "short", "Evidence-based findings organized by journey stage."))),
          column(3, div(class = "cta-card", onclick = "Shiny.setInputValue('jump_to','plan',{priority:'event'});",
                        div(class = "cta-icon", "🎯"), h4("Plan an intervention"),
                        p(class = "short", "ML-scored levers and barriers by actor and stage.")))
        ))
  )
}

ui_how_to_use <- function() {
  div(
    div(class = "how-hero", h1("How to use this map"), p(class = "tagline", "Five cards. Everything you need to get started.")),
    div(class = "flashcard-deck",
        tabsetPanel(type = "pills", id = "flashcard_tabs",
          tabPanel(title = tagList(span(class = "card-pill-num", "1"), "The nodes"), value = "fc1",
            div(class = "flashcard",
                div(class = "fc-eyebrow", "Card 1 of 5"),
                h2(class = "fc-title", "Every rectangle is either an Influence or a Behavior"),
                fluidRow(
                  column(6, div(class = "fc-block fc-influence",
                                div(class = "fc-block-header",
                                    span(class = "fc-node-swatch", style = "background:var(--lever);"), "  ",
                                    span(class = "fc-node-swatch", style = "background:var(--barrier);"),
                                    tags$strong(" Influence node")),
                                tags$ul(class = "fc-list",
                                  tags$li(tags$strong("What it is:"), " A factor that drives or shapes civic behavior."),
                                  tags$li(tags$strong("Coloured green"), " when it enables engagement (Lever)."),
                                  tags$li(tags$strong("Coloured red"), " when it blocks engagement (Barrier)."),
                                  tags$li(tags$strong("Examples:"), " trust in media, access to information, social norms.")))),
                  column(6, div(class = "fc-block fc-behavior",
                                div(class = "fc-block-header",
                                    span(class = "fc-node-swatch", style = "background:var(--behavior-color);"),
                                    tags$strong(" Behavior node")),
                                tags$ul(class = "fc-list",
                                  tags$li(tags$strong("What it is:"), " What actors actually do — the outcome being shaped."),
                                  tags$li(tags$strong("Always shown in mauve/purple."), " No lever/barrier classification."),
                                  tags$li(tags$strong("Examples:"), " sharing civic info, attending public meetings, filing complaints."))))),
                div(class = "fc-note", tags$strong("Node size matters:"), " larger rectangles were mentioned more often in the research interviews."))),
          tabPanel(title = tagList(span(class = "card-pill-num", "2"), "The connections"), value = "fc2",
            div(class = "flashcard",
                div(class = "fc-eyebrow", "Card 2 of 5"),
                h2(class = "fc-title", "Arrows show how influences lead to behaviors"),
                div(class = "fc-connection-grid",
                    div(class = "fc-conn-item", div(class = "fc-arrow-demo lever-arrow", "────→"),
                        div(tags$strong("Green arrow"), p(class = "fc-conn-desc", "A positive connection — this influence ", tags$strong("helps"), " the behavior happen."))),
                    div(class = "fc-conn-item", div(class = "fc-arrow-demo barrier-arrow", "────→"),
                        div(tags$strong("Red arrow"), p(class = "fc-conn-desc", "A negative connection — this influence ", tags$strong("blocks or undermines"), " the behavior."))),
                    div(class = "fc-conn-item", div(class = "fc-arrow-demo loop-arrow", "- - →"),
                        div(tags$strong("Purple dashed arrow"), p(class = "fc-conn-desc", "A feedback loop edge — part of a ", tags$strong("self-reinforcing cycle"), " in the system.")))),
                div(class = "fc-note", tags$strong("💡 Click any node"), " to highlight all its direct connections and dim the rest."))),
          tabPanel(title = tagList(span(class = "card-pill-num", "3"), "Exploring nodes"), value = "fc3",
            div(class = "flashcard",
                div(class = "fc-eyebrow", "Card 3 of 5"),
                h2(class = "fc-title", "Hover and click to dig deeper"),
                div(class = "fc-steps",
                    div(class = "fc-step", div(class = "fc-step-icon", "🖱️"),
                        div(class = "fc-step-body", tags$strong("Hover over a node"),
                            p("A tooltip appears with the node's ", tags$strong("full definition"), ", how many times it was mentioned, and its lever/barrier classification."))),
                    div(class = "fc-step", div(class = "fc-step-icon", "👆"),
                        div(class = "fc-step-body", tags$strong("Click a node"),
                            p("Highlights the selected node and its ", tags$strong("direct neighbors"), " (degree 2). Everything else fades."))),
                    div(class = "fc-step", div(class = "fc-step-icon", "🔍"),
                        div(class = "fc-step-body", tags$strong("Use the search box"),
                            p("Type any keyword in the left panel. Matching nodes are highlighted ", tags$strong("instantly"), ".")))))),
          tabPanel(title = tagList(span(class = "card-pill-num", "4"), "Filters"), value = "fc4",
            div(class = "flashcard",
                div(class = "fc-eyebrow", "Card 4 of 5"),
                h2(class = "fc-title", "Use filters to focus on what matters to you"),
                div(class = "fc-filter-grid",
                    div(class = "fc-filter-item", div(class = "fc-filter-label", "Journey stage"),
                        p("Focus on one of the four stages. ", tags$strong("Start here if you're new to the map."))),
                    div(class = "fc-filter-item", div(class = "fc-filter-label", "Whose perspective"),
                        p("See only the factors relevant to a ", tags$strong("specific actor"), ".")),
                    div(class = "fc-filter-item", div(class = "fc-filter-label", "Show only"),
                        p("Isolate ", tags$strong("levers only"), " or ", tags$strong("barriers only"), ".")),
                    div(class = "fc-filter-item", div(class = "fc-filter-label", "Highlight feedback loops"),
                        p("Tick this to make ", tags$strong("self-reinforcing cycles visible"), " as purple dashed edges."))))),
          tabPanel(title = tagList(span(class = "card-pill-num", "5"), "Other tabs"), value = "fc5",
            div(class = "flashcard",
                div(class = "fc-eyebrow", "Card 5 of 5"),
                h2(class = "fc-title", "The other tabs extend the analysis"),
                fluidRow(
                  column(6, div(class = "fc-tab-card", onclick = "Shiny.setInputValue('jump_to','findings',{priority:'event'});",
                                div(class = "fc-tab-icon", "🔁"), h4("Findings & insights"),
                                p("Evidence-based findings organized by journey stage, ", tags$strong("with what breaks and what helps.")))),
                  column(6, div(class = "fc-tab-card", onclick = "Shiny.setInputValue('jump_to','plan',{priority:'event'});",
                                div(class = "fc-tab-icon", "🎯"), h4("Plan an intervention"),
                                p("ML-scored levers and barriers organized by ", tags$strong("stakeholder and journey stage.")))),
                  column(6, div(class = "fc-tab-card", onclick = "Shiny.setInputValue('jump_to','glossary',{priority:'event'});",
                                div(class = "fc-tab-icon", "📚"), h4("Glossary"),
                                p("Definitions of every construct in the ", tags$strong("research codebook.")))),
                  column(6, div(class = "fc-tab-card", onclick = "Shiny.setInputValue('jump_to','key_terms',{priority:'event'});",
                                div(class = "fc-tab-icon", "🔖"), h4("Key terms"),
                                p("Plain-language definitions of ", tags$strong("COM-B, SEM, feedback loops."))))
                ),
                div(class = "fc-cta", tags$strong("Ready to explore?"), " Head to the ",
                    tags$a(href = "#", onclick = "Shiny.setInputValue('jump_to','journey_map',{priority:'event'});return false;",
                           "Journey map"), " tab to start.")))
        ))
  )
}

ui_journey_map <- function(nodes) {
  node_choices <- c("— jump to a node —" = "", setNames(as.character(nodes$id), nodes$name))
  fluidRow(
    column(3,
      div(class = "map-sidebar",
          div(class = "sb-section",
              div(class = "sb-label", "Journey stage"),
              selectInput("flt_journey", NULL,
                          choices = c("Full system (all stages)" = "All", journey_labels()), selected = "All")),
          div(class = "sb-section",
              div(class = "sb-label", "Whose perspective"),
              selectInput("flt_actor", NULL,
                          choices = c("All actors" = "All", stakeholder_labels()), selected = "All")),
          div(class = "sb-section",
              div(class = "sb-label", "Show only"),
              selectInput("flt_effect", NULL,
                          choices = c("Levers & barriers" = "All", "Levers only" = "Lever", "Barriers only" = "Barrier"),
                          selected = "All")),
          div(class = "sb-section",
              div(class = "sb-label", "Sub-domain"),
              selectInput("flt_subdomain", NULL,
                          choices = c("All sub-domains" = "All",
                            "Capability & Knowledge"         = "Capability and Knowledge",
                            "Incentives & Power"             = "Incentives & Power Dynamics",
                            "Information & Communication"    = "Information & Communication Infrastructure & Environment",
                            "Institutional Systems"          = "Institutional Systems",
                            "Organisational Context"         = "Organisational & External Context",
                            "Psychological Drivers"          = "Psychological and Emotional Drivers",
                            "Social Norms & Networks"        = "Social Norms and Networks",
                            "Trust & Credibility"            = "Trust and Credibility"),
                          selected = "All")),
          div(class = "sb-section",
              div(class = "sb-label", "SEM level"),
              selectInput("flt_sem", NULL,
                          choices = c("All levels" = "All",
                            "Cognitive (individual)"  = "Cognitive",
                            "Social (community)"      = "Social",
                            "Structural (systemic)"   = "Structural"),
                          selected = "All")),
          div(class = "sb-section",
              div(class = "sb-label", "Colour nodes by"),
              selectInput("color_by", NULL,
                          choices = c(
                            "Lever / Barrier (default)" = "effect",
                            "SEM level"                 = "sem",
                            "Sub-domain"                = "subdomain"),
                          selected = "effect")),
          div(class = "sb-section sb-checks",
              checkboxInput("highlight_loops", "Highlight feedback loops", value = TRUE),
              checkboxInput("show_context",
                            tagList("Show in full-map context", tags$span(class = "ctx-hint", "dim non-stage nodes")),
                            value = FALSE),
              div(style = "margin-top:8px;", textInput("search", NULL, placeholder = "🔍 Search nodes…"))),
          div(class = "sb-stats", uiOutput("stat_counts_strip"))
      )
    ),
    column(9,
      uiOutput("journey_narrative"),
      div(class = "node-select-bar",
          div(class = "node-select-label", "Jump to node"),
          div(class = "node-select-input",
              selectizeInput("node_select", label = NULL, choices = node_choices, selected = "",
                             options = list(placeholder = "Search or select a node by name…", maxOptions = 300)))),
      div(class = "network-area", visNetworkOutput("network", height = "600px")),
      div(class = "map-legend",
          div(class = "legend-row", span(class = "swatch-rect", style = "background:var(--lever);"),   span("Lever (influence)")),
          div(class = "legend-row", span(class = "swatch-rect", style = "background:var(--barrier);"), span("Barrier (influence)")),
          div(class = "legend-row", span(class = "swatch-rect", style = "background:var(--behavior-color);"), span("Behavior")),
          div(class = "legend-row", span(class = "swatch-line loop-line"), span(style = "color:var(--loop);", "Feedback loop")),
          div(class = "legend-row", span(class = "swatch-rect", style = "background:#DADADA;border:1px dashed #AAA;"),
              span(style = "color:var(--text-subtle);", "Dimmed (context)")))
    )
  )
}

ui_findings <- function() {
  div(
    div(class = "card",
        h2("Findings & insights from the research"),
        p(class = "section-intro",
          "Evidence-based findings from the Kenya civic engagement study, organized by journey stage. ",
          "Use these to understand what the map is telling you — and where to focus action.")),
    # System-level summary
    div(class = "card card-accent",
        h3("The system in brief"),
        p(SYSTEM_NARRATIVE$summary),
        p(style = "font-size:13px;color:var(--text-muted);font-style:italic;", SYSTEM_NARRATIVE$conclusion)),
    # Journey-stage findings as accordion
    div(
      lapply(JOURNEYS, function(j) {
        n <- narrative_for(j$id)
        if (is.null(n)) return(NULL)
        div(class = "finding-block",
            div(class = "finding-header",
                span(style = "font-size:18px;", j$icon),
                div(
                  h4(style = "margin:0 0 2px;", paste(j$icon, j$label)),
                  p(style = "margin:0;font-size:13px;color:var(--text-muted);", n$headline)
                )
            ),
            div(class = "finding-body",
                p(n$story),
                div(class = "finding-tipping",
                    tags$strong("Tipping point: "), n$tipping_point),
                fluidRow(
                  column(6,
                    div(class = "finding-list finding-breaks",
                        tags$strong("What breaks it:"),
                        tags$ul(lapply(n$what_breaks, tags$li)))),
                  column(6,
                    div(class = "finding-list finding-helps",
                        tags$strong("What helps:"),
                        tags$ul(lapply(n$what_helps, tags$li))))
                )
            )
        )
      })
    ),
    # Key insights cards
    div(class = "card",
        h3("Key cross-cutting insights"),
        p(class = "section-intro", "Four evidence-based findings that cut across all journey stages.")),
    uiOutput("findings_insights_render")
  )
}

ui_plan_intervention <- function() {
  fluidRow(
    column(3,
      div(class = "card card-tight",
          h4("Tailor your intervention"),
          labeled_input(
            selectInput("plan_journey", NULL,
                        choices = c("All stages" = "All", journey_labels()),
                        selected = "All"),
            "Journey stage"),
          br(),
          labeled_input(
            selectInput("plan_actor", NULL,
                        choices = c("All actors" = "All", stakeholder_labels()),
                        selected = "All"),
            "Your role / stakeholder"),
          br(),
          labeled_input(
            selectInput("plan_goal", NULL,
                        choices = c(
                          "Show levers AND barriers" = "both",
                          "Top levers to strengthen"  = "levers",
                          "Top barriers to remove"    = "barriers"),
                        selected = "both"),
            "Focus"),
          br(),
          div(style = "background:var(--accent-light);border-left:3px solid var(--accent);padding:10px 12px;border-radius:0 4px 4px 0;font-size:12px;color:var(--text-muted);",
              tags$strong("How scores work: "),
              "Each factor is scored by: how often it was mentioned (frequency), ",
              "how consistently it acts as a lever or barrier (confidence), ",
              "and whether it's relevant to your selected actor and stage (relevance boost).")
      )
    ),
    column(9,
      uiOutput("plan_render")
    )
  )
}

ui_glossary <- function() {
  div(
    div(class = "card",
        h2("Glossary"),
        p(class = "section-intro",
          "Definitions for all key terms, influence drivers, sub-domains, and research constructs.")),
    tabsetPanel(type = "pills",
      tabPanel("Influence drivers & sub-domains",
        div(class = "card", style = "margin-top:16px;", uiOutput("codebook_render"))),
      tabPanel("Research codebook",
        div(class = "card", style = "margin-top:16px;", uiOutput("glossary_render")))
    )
  )
}

ui_key_terms <- function() {
  div(
    div(class = "card",
        h2("Key terms & frameworks"),
        p(class = "section-intro",
          "Plain-language definitions of COM-B, SEM, levers, barriers, and feedback loops.")),
    div(class = "card", uiOutput("key_terms_render"))
  )
}


ui_about <- function() {
  div(class = "card",
      h2("About this map"),
      p("This dashboard visualises the behavioural system around civic engagement in Kenya. ",
        "The data comes from structured interviews with citizens, civil society organizations, ",
        "policymakers, local government officials, media professionals, religious leaders, and social media actors."),
      h3("Methodology"),
      p("Each row in the underlying matrix records one observation: an actor described an influence and the behavior it produced, ",
        "with a direction (does it help or block civic engagement?) and a mention count. We aggregated by influence and behavior, then ",
        "applied a ", tags$strong("plurality rule"), " to classify each influence as a lever or barrier."),
      h3("Frameworks"),
      tags$ul(
        tags$li(tags$strong("COM-B: "), "Capability, Opportunity, Motivation → Behavior. ",
                tags$a(href = "https://thedecisionlab.com/reference-guide/organizational-behavior/the-com-b-model-for-behavior-change", target = "_blank", "Learn more →")),
        tags$li(tags$strong("Social-ecological model (SEM): "), "Nested layers of influence. ",
                tags$a(href = "https://www.couragetoact.ca/blog/socioecological-model", target = "_blank", "Learn more →")),
        tags$li(tags$strong("Causal loop diagrams: "), "Systems-thinking technique for reinforcing/balancing loops. ",
                tags$a(href = "https://thesystemsthinker.com/causal-loop-construction-the-basics/", target = "_blank", "Learn more →"))
      ),
      h3("Credits"),
      p("Original analysis and matrix: research team. Dashboard: Busara BeGov_up Team.")
  )
}

# ============================================================
# 11. SERVER
# ============================================================
build_server <- function(nodes, edges) {
  function(input, output, session) {

    observeEvent(input$jump_to, {
      target <- input$jump_to
      if (target %in% c("how_to_use", "journey_map", "findings", "plan", "glossary", "key_terms", "about")) {
        updateTabsetPanel(session, "main_tabs", selected = target)
      } else if (target %in% journey_ids()) {
        updateTabsetPanel(session, "main_tabs", selected = "journey_map")
        updateSelectInput(session, "flt_journey", selected = target)
      }
    }, ignoreInit = TRUE)

    observeEvent(input$node_select, {
      req(input$node_select, nzchar(input$node_select))
      node_id <- as.integer(input$node_select)
      visNetworkProxy("network") %>%
        visSelectNodes(id = node_id) %>%
        visFocus(id = node_id, scale = 1.2, animation = list(duration = 600, easingFunction = "easeInOutQuad"))
    }, ignoreInit = TRUE)

    CTX_DIM_BG     <- "#DADADA"
    CTX_DIM_BORDER <- "#BBBBBB"
    CTX_DIM_FONT   <- "#AAAAAA"

    compute_match <- function(df) {
      matched <- rep(TRUE, nrow(df))
      if (!is.null(input$flt_journey) && input$flt_journey != "All")
        matched <- matched & grepl(input$flt_journey, df$journeys, fixed = TRUE)
      if (!is.null(input$flt_actor) && input$flt_actor != "All")
        matched <- matched & grepl(input$flt_actor, df$actors, fixed = TRUE)
      if (!is.null(input$flt_effect) && input$flt_effect != "All")
        matched <- matched & (df$effect_type == input$flt_effect)
      if (!is.null(input$flt_subdomain) && input$flt_subdomain != "All")
        matched <- matched & (!is.na(df$sub_domain) & grepl(input$flt_subdomain, df$sub_domain, fixed = TRUE))
      if (!is.null(input$flt_sem) && input$flt_sem != "All")
        matched <- matched & (!is.na(df$sem_level) & grepl(input$flt_sem, df$sem_level, fixed = TRUE))
      if (!is.null(input$search) && nzchar(input$search)) {
        q <- tolower(input$search)
        matched <- matched & (grepl(q, tolower(df$name), fixed = TRUE) |
                              grepl(q, tolower(ifelse(is.na(df$description), "", df$description)), fixed = TRUE))
      }
      matched
    }

    any_filter_active <- reactive({
      journey_on   <- !is.null(input$flt_journey)   && input$flt_journey   != "All"
      actor_on     <- !is.null(input$flt_actor)     && input$flt_actor     != "All"
      effect_on    <- !is.null(input$flt_effect)    && input$flt_effect    != "All"
      search_on    <- !is.null(input$search)         && nzchar(input$search)
      subdomain_on <- !is.null(input$flt_subdomain) && input$flt_subdomain != "All"
      sem_on       <- !is.null(input$flt_sem)       && input$flt_sem       != "All"
      journey_on || actor_on || effect_on || search_on || subdomain_on || sem_on
    })

    filtered_nodes <- reactive({
      df      <- nodes
      matched <- compute_match(df)
      use_ctx <- isTRUE(input$show_context) && any_filter_active()
      if (use_ctx) {
        df$color.background <- ifelse(matched, df$color.background, CTX_DIM_BG)
        df$color.border     <- ifelse(matched, df$color.border,     CTX_DIM_BORDER)
        df$font.color       <- ifelse(matched, df$font.color,       CTX_DIM_FONT)
        df$borderWidth      <- ifelse(matched, df$borderWidth,      1)
      } else {
        df <- df[matched, ]
      }
      df
    })

    SEM_COLORS <- c(
      Cognitive  = "#3B5478",
      Social     = "#7C4A6E",
      Structural = "#2D7A4F"
    )
    SUBDOMAIN_COLORS <- c(
      "Capability and Knowledge"                               = "#3B5478",
      "Incentives & Power Dynamics"                           = "#C9982B",
      "Information & Communication Infrastructure & Environment" = "#6B4FA5",
      "Institutional Systems"                                 = "#2D7A4F",
      "Organisational & External Context"                     = "#5A6273",
      "Psychological and Emotional Drivers"                   = "#B7472A",
      "Social Norms and Networks"                             = "#7C4A6E",
      "Trust and Credibility"                                 = "#1E2A3A"
    )

    colored_nodes <- reactive({
      df <- filtered_nodes()
      cb <- input$color_by
      if (is.null(cb) || cb == "effect") return(df)
      if (cb == "sem") {
        df$color.background <- ifelse(
          !is.na(df$sem_level) & df$sem_level != "" & df$type == "Influence",
          SEM_COLORS[df$sem_level],
          df$color.background)
      } else if (cb == "subdomain") {
        df$color.background <- ifelse(
          !is.na(df$sub_domain) & df$sub_domain != "" & df$type == "Influence",
          SUBDOMAIN_COLORS[df$sub_domain],
          df$color.background)
      }
      df
    })

    filtered_edges <- reactive({
      f_nodes <- filtered_nodes()
      matched <- compute_match(nodes)
      use_ctx <- isTRUE(input$show_context) && any_filter_active()
      if (use_ctx) {
        ids <- f_nodes$id
        e   <- edges[edges$from %in% ids & edges$to %in% ids, ]
        matched_ids     <- nodes$id[matched]
        is_matched_edge <- (e$from %in% matched_ids) & (e$to %in% matched_ids)
        e$color <- ifelse(is_matched_edge, e$color, CTX_DIM_BORDER)
        e$width <- ifelse(is_matched_edge, e$width, 0.8)
      } else {
        ids <- f_nodes$id
        e   <- edges[edges$from %in% ids & edges$to %in% ids, ]
        if (!is.null(input$flt_journey) && input$flt_journey != "All")
          e <- e[grepl(input$flt_journey, e$journeys, fixed = TRUE), ]
      }
      style_loop_edges(e, highlight = isTRUE(input$highlight_loops))
    })

    output$stat_counts_strip <- renderUI({
      f_n  <- filtered_nodes()
      f_e  <- filtered_edges()
      n_lv <- sum(f_n$effect_type == "Lever",  na.rm = TRUE)
      n_br <- sum(f_n$effect_type == "Barrier", na.rm = TRUE)
      n_lp <- sum(f_e$is_loop,                  na.rm = TRUE)
      div(class = "stat-strip",
          span(class = "stat-chip", tags$strong(nrow(f_n)), " nodes"),
          span(class = "stat-sep", "·"),
          span(class = "stat-chip", tags$strong(nrow(f_e)), " connections"),
          span(class = "stat-sep", "·"),
          span(class = "stat-chip stat-chip-lever",   tags$strong(n_lv), " levers"),
          span(class = "stat-chip stat-chip-barrier", tags$strong(n_br), " barriers"),
          if (n_lp > 0) span(class = "stat-chip stat-chip-loop", tags$strong(n_lp), " loop edges")
      )
    })

    output$journey_narrative <- renderUI({
      sel <- input$flt_journey
      if (is.null(sel) || sel == "All") return(NULL)
      n <- narrative_for(sel)
      if (is.null(n)) return(NULL)
      icon <- ""
      for (j in JOURNEYS) if (j$id == sel) { icon <- j$icon; break }
      div(class = "narrative-bar",
          div(class = "narrative-bar-header",
              span(class = "narrative-icon", icon),
              h4(class = "narrative-headline", n$headline),
              span(class = "narrative-stage-tag", sel)),
          div(class = "narrative-body",
              p(class = "narrative-story", n$story),
              div(class = "narrative-tipping", tags$strong("⚡ Tipping point: "), n$tipping_point))
      )
    })

    output$network <- renderVisNetwork({
      f_nodes <- colored_nodes()
      f_edges <- filtered_edges()
      validate(need(nrow(f_nodes) > 0, "No nodes match the current filters. Try widening them."))

      f_nodes$label <- f_nodes$name
      f_nodes$title <- build_node_tooltips(f_nodes, GLOSSARY)
      updateSelectizeInput(session, "node_select", selected = "")

      MAX_LABEL <- 32L
      f_nodes$label <- ifelse(nchar(f_nodes$name) > MAX_LABEL,
                              paste0(substr(f_nodes$name, 1L, MAX_LABEL - 1L), "…"),
                              f_nodes$name)

      n_nodes    <- nrow(f_nodes)
      grav_const <- dplyr::case_when(n_nodes > 80 ~ -14000, n_nodes > 40 ~ -10000, n_nodes > 20 ~ -7000, TRUE ~ -5000)
      spring_len <- dplyr::case_when(n_nodes > 80 ~ 320,    n_nodes > 40 ~ 270,    n_nodes > 20 ~ 220,   TRUE ~ 180)
      stab_iters <- dplyr::case_when(n_nodes > 80 ~ 2000L,  n_nodes > 40 ~ 1500L,  TRUE ~ 1000L)

      visNetwork(f_nodes, f_edges, width = "100%") %>%
        visEdges(arrows = list(to = list(enabled = TRUE, scaleFactor = 0.6)),
                 smooth = list(enabled = TRUE, type = "curvedCW", roundness = 0.2),
                 length = spring_len) %>%
        visNodes(margin  = list(top = 8, right = 14, bottom = 8, left = 14),
                 shadow  = list(enabled = TRUE, size = 3),
                 scaling = list(min = 14, max = 36),
                 widthConstraint = list(minimum = 60, maximum = 140)) %>%
        visOptions(highlightNearest = list(enabled = TRUE, degree = 2, hover = TRUE),
                   nodesIdSelection = FALSE) %>%
        visInteraction(hover = TRUE, tooltipDelay = 120, navigationButtons = TRUE,
                       keyboard = TRUE, zoomView = TRUE) %>%
        visPhysics(solver = "barnesHut",
                   stabilization = list(enabled = TRUE, iterations = stab_iters,
                                        updateInterval = 50, onlyDynamicEdges = FALSE, fit = TRUE),
                   barnesHut = list(gravitationalConstant = grav_const, centralGravity = 0.15,
                                    springLength = spring_len, springConstant = 0.04,
                                    damping = 0.12, avoidOverlap = 1))
    })

    output$loops_render <- renderUI({
      cards <- lapply(NAMED_LOOPS, function(loop) {
        div(class = "loop-card", style = paste0("border-left-color:", loop$color, ";"),
            div(style = "display:flex;align-items:baseline;justify-content:space-between;gap:12px;",
                h4(loop$name), span(class = "severity", paste(loop$severity, "·", loop$type))),
            p(loop$description),
            div(style = "margin-top:12px;", tags$strong("Where it shows up: "),
                span(style = "font-size:13px;", paste(loop$nodes, collapse = " → "))),
            div(style = "margin-top:12px;", tags$strong("How to weaken it:"),
                tags$ul(lapply(loop$breakers, tags$li))))
      })
      do.call(tagList, cards)
    })

    output$recommendations_render <- renderUI({
      sel <- input$rec_journey
      sug <- suggestions_for(sel)
      if (is.null(sug)) return(div(class = "card", p("No recommendations available for this stage yet.")))
      stakeholder_panels <- lapply(names(sug$by_stakeholder), function(stk) {
        s    <- sug$by_stakeholder[[stk]]
        icon <- "•"
        for (sx in STAKEHOLDERS) if (sx$id == stk) icon <- sx$icon
        div(class = "rec-panel",
            div(class = "stakeholder-title", span(style = "font-size:18px;", icon), tags$strong(stk)),
            div(class = "stakeholder-emphasis", tags$strong("Strategic emphasis: "), s$emphasis),
            tags$ul(lapply(s$items, tags$li)))
      })
      tagList(div(class = "card", h2(sug$title),
                  p(style = "color:var(--text-muted);max-width:720px;", sug$cross_cutting)),
              do.call(tagList, stakeholder_panels))
    })

    output$glossary_render <- renderUI({
      if (length(GLOSSARY_CODEBOOK) == 0)
        return(p(style = "color:var(--text-muted);", "Glossary CSV not found. Place data/glossary_constructs.csv in the app folder."))
      items <- lapply(GLOSSARY_CODEBOOK, function(row) {
        if (row$is_section) {
          div(class = "glossary-section-header",
              span(class = "glossary-section-id", row$row_id),
              span(class = "glossary-section-title", row$term),
              if (nzchar(row$definition)) p(class = "glossary-section-desc", row$definition) else NULL)
        } else {
          div(class = "glossary-row",
              div(class = "glossary-row-inner",
                  span(class = "glossary-row-num", row$row_id),
                  div(div(class = "glossary-term", row$term),
                      div(class = "glossary-meaning", row$definition))))
        }
      })
      do.call(tagList, items)
    })

    output$key_terms_render <- renderUI({
      rows <- lapply(seq_len(nrow(GLOSSARY_FRAMEWORK)), function(i) {
        term    <- GLOSSARY_FRAMEWORK$term[i]
        meaning <- GLOSSARY_FRAMEWORK$plain_meaning[i]
        link    <- GLOSSARY_FRAMEWORK$learn_more_url[i]
        learn_more <- if (!is.na(link) && nzchar(link))
          tags$a(class = "glossary-link", href = link, target = "_blank", "Learn more →") else NULL
        div(class = "glossary-row",
            div(class = "glossary-term", term),
            div(class = "glossary-meaning", meaning),
            learn_more)
      })
      do.call(tagList, rows)
    })

    output$codebook_render <- renderUI({
      cats <- unique(CODEBOOK_TERMS$category)
      sections <- lapply(cats, function(cat) {
        rows <- CODEBOOK_TERMS[CODEBOOK_TERMS$category == cat, ]
        tagList(
          div(class = "glossary-section-header",
              span(class = "glossary-section-title", cat)),
          lapply(seq_len(nrow(rows)), function(i)
            div(class = "glossary-row",
                div(class = "glossary-term",    rows$term[i]),
                div(class = "glossary-meaning", rows$definition[i])))
        )
      })
      do.call(tagList, sections)
    })

    output$findings_insights_render <- renderUI({
      cards <- lapply(KEY_INSIGHTS, function(ins) {
        body_content <- if (!is.null(ins$cognitive)) {
          fluidRow(
            column(6,
              div(style = paste0("background:#F4E9CC;border-left:4px solid ", PALETTE$accent,
                                 ";padding:12px 16px;border-radius:0 6px 6px 0;margin-bottom:12px;"),
                  tags$strong(ins$cognitive$title),
                  tags$p(style = "font-size:12px;color:var(--text-muted);margin:2px 0 8px;", ins$cognitive$subtitle),
                  tags$ul(style = "font-size:13px;padding-left:18px;margin:0;",
                          lapply(ins$cognitive$points, tags$li)))),
            column(6,
              div(style = paste0("background:#F2DCD3;border-left:4px solid ", PALETTE$barrier,
                                 ";padding:12px 16px;border-radius:0 6px 6px 0;margin-bottom:12px;"),
                  tags$strong(ins$structural$title),
                  tags$p(style = "font-size:12px;color:var(--text-muted);margin:2px 0 8px;", ins$structural$subtitle),
                  tags$ul(style = "font-size:13px;padding-left:18px;margin:0;",
                          lapply(ins$structural$points, tags$li))))
          )
        } else if (!is.null(ins$systems)) {
          fluidRow(lapply(ins$systems, function(sys) {
            column(4,
              div(style = paste0("background:", sys$color, "15;border-left:4px solid ", sys$color,
                                 ";padding:12px 16px;border-radius:0 6px 6px 0;margin-bottom:12px;"),
                  tags$strong(style = paste0("color:", sys$color, ";"), sys$name),
                  tags$p(style = "font-size:11px;color:var(--text-muted);margin:2px 0 6px;font-style:italic;", sys$elements),
                  tags$p(style = "font-size:13px;margin:0 0 6px;", sys$role),
                  tags$p(style = paste0("font-size:12px;color:", sys$color, ";font-weight:600;margin:0;"), sys$leverage)))
          }))
        } else {
          tagList(
            tags$ul(style = "font-size:13px;padding-left:18px;", lapply(ins$points, tags$li)),
            if (!is.null(ins$pathway))
              div(style = paste0("background:#E1D9F1;border-left:4px solid ", PALETTE$loop,
                                 ";padding:10px 14px;border-radius:0 6px 6px 0;font-size:13px;margin-top:10px;"),
                  tags$strong("Pathway: "), ins$pathway)
          )
        }
        div(class = "card", style = "margin-bottom:16px;",
            div(style = "display:flex;align-items:baseline;gap:10px;margin-bottom:8px;",
                span(style = "font-size:18px;", ins$icon),
                h4(style = "margin:0;color:var(--text-muted);font-size:13px;font-weight:600;", ins$question)),
            h3(style = "margin:0 0 12px;font-size:16px;", ins$headline),
            body_content,
            div(style = paste0("background:", PALETTE$lever_light, ";border-left:4px solid ", PALETTE$lever,
                               ";padding:10px 14px;border-radius:0 6px 6px 0;font-size:13px;margin-top:12px;"),
                tags$strong("Key takeaway: "), ins$takeaway))
      })
      do.call(tagList, cards)
    })

    score_node_ml <- function(n_row, journey_sel, actor_sel) {
      base  <- (n_row$mentions %||% 1) * (n_row$effect_score %||% 1)
      boost <- 1
      if (!is.null(journey_sel) && journey_sel != "All" &&
          !is.null(n_row$journeys) && grepl(journey_sel, n_row$journeys, fixed = TRUE))
        boost <- boost * 1.3
      if (!is.null(actor_sel) && actor_sel != "All" &&
          !is.null(n_row$actors) && grepl(actor_sel, n_row$actors, fixed = TRUE))
        boost <- boost * 1.4
      base * boost
    }

    output$plan_render <- renderUI({
      journey_sel <- input$plan_journey
      actor_sel   <- input$plan_actor
      goal_sel    <- input$plan_goal

      n <- nodes[nodes$type == "Influence", ]
      levers   <- n[n$effect_type == "Lever",   ]
      barriers <- n[n$effect_type == "Barrier", ]

      score_df <- function(df) {
        if (nrow(df) == 0) return(df)
        df$ml_score <- sapply(seq_len(nrow(df)), function(i)
          score_node_ml(df[i, ], journey_sel, actor_sel))
        df[order(-df$ml_score), ][seq_len(min(6, nrow(df))), ]
      }

      levers   <- score_df(levers)
      barriers <- score_df(barriers)

      sug <- suggestions_for(if (journey_sel == "All") "Taking Action" else journey_sel)

      max_score <- max(c(levers$ml_score, barriers$ml_score), na.rm = TRUE)
      if (is.na(max_score) || max_score == 0) max_score <- 1

      render_node_card <- function(nd, bg, border_color) {
        score_pct <- round(min(100, (nd$ml_score / max_score) * 100))
        div(style = paste0("background:", bg, ";border-left:4px solid ", border_color,
                           ";padding:10px 14px;border-radius:0 6px 6px 0;margin-bottom:8px;"),
            div(style = "display:flex;justify-content:space-between;align-items:baseline;",
                tags$strong(nd$name),
                div(
                  span(style = paste0("font-size:11px;color:", border_color, ";font-weight:700;margin-right:8px;"),
                       paste0(nd$mentions, "x cited")),
                  span(style = paste0("font-size:11px;background:", border_color,
                                      "22;color:", border_color, ";font-weight:600;padding:1px 6px;border-radius:10px;"),
                       paste0("score: ", score_pct, "%"))
                )),
            if (!is.na(nd$description) && nzchar(nd$description))
              tags$p(style = "font-size:12px;color:var(--text-muted);margin:4px 0 0;",
                     substr(nd$description, 1, 160))
        )
      }

      levers_panel <- if (nrow(levers) > 0 && goal_sel %in% c("both", "levers")) {
        div(class = "card",
            h4(style = paste0("color:", PALETTE$lever, ";"), "Top levers to strengthen"),
            p(style = "font-size:12px;color:var(--text-muted);margin-bottom:12px;",
              "ML-ranked by mention frequency, effect confidence, and relevance to your selected stage and actor."),
            lapply(seq_len(nrow(levers)), function(i)
              render_node_card(levers[i, ], PALETTE$lever_light, PALETTE$lever)))
      }

      barriers_panel <- if (nrow(barriers) > 0 && goal_sel %in% c("both", "barriers")) {
        div(class = "card",
            h4(style = paste0("color:", PALETTE$barrier, ";"), "Top barriers to address"),
            p(style = "font-size:12px;color:var(--text-muted);margin-bottom:12px;",
              "ML-ranked by mention frequency, effect confidence, and relevance to your selected stage and actor."),
            lapply(seq_len(nrow(barriers)), function(i)
              render_node_card(barriers[i, ], PALETTE$barrier_light, PALETTE$barrier)))
      }

      sug_panel <- if (!is.null(sug)) {
        stk_panels <- if (!is.null(actor_sel) && actor_sel != "All" &&
                          actor_sel %in% names(sug$by_stakeholder)) {
          s    <- sug$by_stakeholder[[actor_sel]]
          list(div(class = "card",
                   h4(paste("Recommendations for:", actor_sel)),
                   p(style = "font-size:13px;color:var(--text-muted);margin-bottom:8px;",
                     tags$strong("Strategic emphasis: "), s$emphasis),
                   tags$ul(lapply(s$items, tags$li))))
        } else {
          lapply(names(sug$by_stakeholder), function(stk) {
            s <- sug$by_stakeholder[[stk]]
            div(class = "card", style = "margin-bottom:10px;",
                h5(style = "margin:0 0 4px;", stk),
                p(style = "font-size:12px;color:var(--text-muted);margin-bottom:6px;",
                  tags$strong("Emphasis: "), s$emphasis),
                tags$ul(style = "font-size:13px;", lapply(s$items, tags$li)))
          })
        }
        tagList(
          div(class = "card", h3(sug$title),
              p(style = "color:var(--text-muted);max-width:720px;font-size:13px;", sug$cross_cutting)),
          do.call(tagList, stk_panels)
        )
      }

      empty_msg <- if ((is.null(levers_panel) && is.null(barriers_panel)) || nrow(n) == 0)
        div(class = "card", p(style = "color:var(--text-muted);",
            "No nodes match the current filters. Try selecting 'All actors' or 'All stages'."))

      tagList(
        if (!is.null(levers_panel))   levers_panel,
        if (!is.null(barriers_panel)) barriers_panel,
        if (!is.null(sug_panel))      sug_panel,
        if (!is.null(empty_msg))      empty_msg
      )
    })

    output$key_insights_render <- renderUI({
      cards <- lapply(KEY_INSIGHTS, function(ins) {
        # Build body depending on insight type
        body_content <- if (!is.null(ins$cognitive)) {
          # awareness_to_action insight with two-column layout
          tagList(
            fluidRow(
              column(6,
                div(style = paste0("background:#F4E9CC;border-left:4px solid ", PALETTE$accent, ";padding:12px 16px;border-radius:0 6px 6px 0;margin-bottom:12px;"),
                    tags$strong(ins$cognitive$title),
                    tags$p(style = "font-size:12px;color:var(--text-muted);margin:2px 0 8px;", ins$cognitive$subtitle),
                    tags$ul(style = "font-size:13px;padding-left:18px;margin:0;",
                            lapply(ins$cognitive$points, tags$li)))
              ),
              column(6,
                div(style = paste0("background:#F2DCD3;border-left:4px solid ", PALETTE$barrier, ";padding:12px 16px;border-radius:0 6px 6px 0;margin-bottom:12px;"),
                    tags$strong(ins$structural$title),
                    tags$p(style = "font-size:12px;color:var(--text-muted);margin:2px 0 8px;", ins$structural$subtitle),
                    tags$ul(style = "font-size:13px;padding-left:18px;margin:0;",
                            lapply(ins$structural$points, tags$li)))
              )
            )
          )
        } else if (!is.null(ins$systems)) {
          # subsystems insight with three colored panels
          tagList(
            fluidRow(
              lapply(ins$systems, function(sys) {
                column(4,
                  div(style = paste0("background:", sys$color, "15;border-left:4px solid ", sys$color, ";padding:12px 16px;border-radius:0 6px 6px 0;margin-bottom:12px;"),
                      tags$strong(style = paste0("color:", sys$color, ";"), sys$name),
                      tags$p(style = "font-size:11px;color:var(--text-muted);margin:2px 0 6px;font-style:italic;", sys$elements),
                      tags$p(style = "font-size:13px;margin:0 0 6px;", sys$role),
                      tags$p(style = paste0("font-size:12px;color:", sys$color, ";font-weight:600;margin:0;"), sys$leverage))
                )
              })
            )
          )
        } else {
          # fear_breaks_loop / govt_breaks_loop — plain bullet list + pathway
          tagList(
            tags$ul(style = "font-size:13px;padding-left:18px;",
                    lapply(ins$points, tags$li)),
            if (!is.null(ins$pathway))
              div(style = paste0("background:#E1D9F1;border-left:4px solid ", PALETTE$loop, ";padding:10px 14px;border-radius:0 6px 6px 0;font-size:13px;margin-top:10px;"),
                  tags$strong("Pathway: "), ins$pathway)
          )
        }

        div(class = "card",
            style = "margin-bottom:16px;",
            div(style = "display:flex;align-items:baseline;gap:10px;margin-bottom:8px;",
                span(style = "font-size:18px;", ins$icon),
                h4(style = "margin:0;color:var(--text-muted);font-size:13px;font-weight:600;", ins$question)),
            h3(style = "margin:0 0 12px;font-size:16px;", ins$headline),
            body_content,
            div(style = paste0("background:", PALETTE$lever_light, ";border-left:4px solid ", PALETTE$lever, ";padding:10px 14px;border-radius:0 6px 6px 0;font-size:13px;margin-top:12px;"),
                tags$strong("Key takeaway: "), ins$takeaway)
        )
      })
      do.call(tagList, cards)
    })

    output$strategy_render <- renderUI({
      actor_sel   <- input$adv_actor
      journey_sel <- input$adv_journey
      goal_sel    <- input$adv_goal

      # Filter nodes
      n <- nodes
      if (!is.null(actor_sel) && actor_sel != "All")
        n <- n[grepl(actor_sel, n$actors, fixed = TRUE), ]
      if (!is.null(journey_sel) && journey_sel != "All")
        n <- n[grepl(journey_sel, n$journeys, fixed = TRUE), ]

      # Separate levers and barriers
      levers   <- n[n$type == "Influence" & n$effect_type == "Lever",  ]
      barriers <- n[n$type == "Influence" & n$effect_type == "Barrier", ]

      # Sort by mentions (desc), take top 5
      levers   <- levers[order(-levers$mentions),   ][seq_len(min(5, nrow(levers))),   ]
      barriers <- barriers[order(-barriers$mentions),][seq_len(min(5, nrow(barriers))), ]

      # Pick relevant key insight
      relevant_insight <- if (!is.null(journey_sel) && journey_sel == "Taking Action") {
        KEY_INSIGHTS[[1]]
      } else if (!is.null(journey_sel) && journey_sel == "Sharing Information") {
        KEY_INSIGHTS[[2]]
      } else if (!is.null(journey_sel) && journey_sel == "Respond to Civic Action") {
        KEY_INSIGHTS[[3]]
      } else {
        KEY_INSIGHTS[[4]]  # subsystems overview as default
      }

      render_node_card <- function(nd, type_label, bg, border_color) {
        div(style = paste0("background:", bg, ";border-left:4px solid ", border_color,
                           ";padding:10px 14px;border-radius:0 6px 6px 0;margin-bottom:8px;"),
            div(style = "display:flex;justify-content:space-between;align-items:baseline;",
                tags$strong(nd$name),
                span(style = paste0("font-size:11px;color:", border_color, ";font-weight:700;"),
                     paste0(nd$mentions, "x cited"))),
            if (!is.na(nd$description) && nzchar(nd$description))
              tags$p(style = "font-size:12px;color:var(--text-muted);margin:4px 0 0;",
                     substr(nd$description, 1, 160))
        )
      }

      levers_panel <- if (nrow(levers) > 0 && goal_sel %in% c("both", "levers")) {
        div(class = "card",
            h4(style = paste0("color:", PALETTE$lever, ";"), "Top levers to strengthen"),
            p(style = "font-size:12px;color:var(--text-muted);margin-bottom:12px;",
              "Ranked by mention count — focus here first for the highest-confidence gains."),
            lapply(seq_len(nrow(levers)), function(i) {
              render_node_card(levers[i, ], "Lever", PALETTE$lever_light, PALETTE$lever)
            })
        )
      }

      barriers_panel <- if (nrow(barriers) > 0 && goal_sel %in% c("both", "barriers")) {
        div(class = "card",
            h4(style = paste0("color:", PALETTE$barrier, ";"), "Top barriers to remove"),
            p(style = "font-size:12px;color:var(--text-muted);margin-bottom:12px;",
              "Ranked by mention count — these are the most frequently cited obstacles."),
            lapply(seq_len(nrow(barriers)), function(i) {
              render_node_card(barriers[i, ], "Barrier", PALETTE$barrier_light, PALETTE$barrier)
            })
        )
      }

      insight_panel <- div(class = "card",
        h4("Relevant key insight"),
        div(style = "display:flex;gap:10px;align-items:baseline;margin-bottom:8px;",
            span(style = "font-size:18px;", relevant_insight$icon),
            span(style = "font-size:13px;font-weight:600;color:var(--text-muted);",
                 relevant_insight$question)),
        h5(style = "margin:0 0 8px;", relevant_insight$headline),
        div(style = paste0("background:", PALETTE$lever_light, ";border-left:4px solid ", PALETTE$lever,
                           ";padding:10px 14px;border-radius:0 6px 6px 0;font-size:13px;"),
            tags$strong("Takeaway: "), relevant_insight$takeaway)
      )

      empty_msg <- if (nrow(n) == 0)
        div(class = "card", p(style = "color:var(--text-muted);",
            "No nodes match the current filters. Try selecting 'All actors' or 'All stages'."))

      tagList(empty_msg, insight_panel,
              if (!is.null(levers_panel)) levers_panel,
              if (!is.null(barriers_panel)) barriers_panel)
    })
  }
}

# ============================================================
# 12. LAUNCH
# ============================================================
message("Loading matrix...")
matrix_df <- load_matrix("data/main_matrix.tsv")
message("  → ", nrow(matrix_df), " rows")

message("Building nodes and edges...")
nodes <- build_nodes(matrix_df)
edges <- build_edges(matrix_df, nodes)
edges <- mark_feedback_edges(edges, nodes)
message("  → ", nrow(nodes), " nodes, ", nrow(edges), " edges")

shinyApp(ui = build_ui(nodes, edges), server = build_server(nodes, edges))
