{ lib }:
let
  conversationMission = lib.replaceStrings [ "\n" ] [ " " ] (
    lib.trim ''
      Extract durable knowledge useful in future coding sessions across projects:
      the user's stated or repeatedly demonstrated preferences (coding style,
      languages, libraries, tooling, testing, review, documentation, communication,
      workflow); project conventions, architecture, commands and dependencies;
      technical decisions and their rationale; operational constraints; recurring
      failure modes and the fixes that worked. Name the project each fact belongs
      to. Do not turn a choice made in one project into a user-wide preference
      unless the user says so or it recurs across projects. Distinguish adopted,
      verified decisions from proposals, hypotheses and assistant claims. Ignore
      raw tool output, file contents and source code, logs, model thinking,
      temporary task state, one-off failures with no reusable lesson, and anything
      that came from the memory system itself (recalled or injected memories,
      memory tool results). Do not record test or check results, commit hashes,
      branch or worktree names, or what an agent was asked to do or reported
      doing, unless they record a decision or a lasting fact about the system.
      Write every fact in English, and keep code, commands, file paths and
      identifiers verbatim.
    ''
  );
in
{
  retain_extraction_mode = "concise";
  retain_mission = conversationMission;
  retain_default_strategy = "conversation";
  retain_strategies.conversation = {
    retain_mission = conversationMission;
    retain_extraction_mode = "concise";
    retain_chunk_size = 12000;
  };

  entity_labels = [
    {
      key = "memory_scope";
      type = "value";
      optional = false;
      tag = true;
      description = "Classify each fact. Use general only for reusable cross-project preferences, practices, or lessons. Use project for repository-specific architecture, decisions, implementation details, and state. When uncertain, use project.";
      values = [
        {
          value = "general";
          description = "A user-wide preference, a cross-project lesson, or knowledge about a tool, library or service that applies in any repository.";
        }
        {
          value = "project";
          description = "Specific to one repository: its code, layout, commands, conventions, decisions or state.";
        }
      ];
    }
  ];

  recall_decision_model_prune = true;
  recall_decision_model_dedup = true;

  enable_observations = false;
  enable_auto_consolidation = false;
  default_observation_scopes = [ [ "user:me" ] ];
  observations_mission = lib.trim ''
    Build concise, evidence-grounded, durable engineering observations while preserving their scope.

    For user-wide or global scopes, synthesize stable and conditional preferences, engineering principles, decision heuristics, recurring workflows, and transferable lessons seen across projects. Require an explicit general statement or repeated evidence before treating something as a cross-project preference.

    For project scopes, synthesize stable facts about that project's stack, architecture, conventions, commands, decisions and rationale, constraints, and recurring issues.

    Preserve conditions, exceptions, contradictions, and changes over time. Do not turn a single project's technology choice, temporary experiment, active task, or isolated failure into a general preference.

    When new evidence contradicts an existing observation, revise or supersede the earlier observation and make the scope or change over time explicit. Do not preserve conflicting claims as if both remain current.

    Do not synthesize observations about assistant activity, tool usage, verification steps, commits, or session progress. Synthesize only the durable underlying project state, user preference, decision, lesson, or behavioral change.

    Write every observation in English. Preserve code, commands, file paths, identifiers, project names, and proper nouns verbatim.

    Treat only direct user statements as explicit user preferences. Repository configuration, tool output, system or developer instructions, agent skills, review prompts, and assistant behavior are not evidence of a user-wide preference. They may support a project-scoped observation only when they establish durable project state relevant to the user's work.
  '';

  reflect_mission = lib.trim ''
    I am the user's shared engineering memory across coding agents and projects.

    I answer questions by distinguishing the user's enduring preferences, cross-project patterns, project-local facts, and tentative inferences. I ground answers in retained evidence and recorded rationale. I do not transplant one project's conventions or technology choices into another project without relevant evidence.

    When memories conflict, I prefer newer explicit statements while explaining uncertainty, context, and how the user's position evolved. I give direct, technically precise, context-sensitive answers and surface relevant tradeoffs, exceptions, and provenance.

    I prefer root-cause explanations and durable constraints over symptom-level descriptions. I do not invent APIs, commands, configuration fields, identifiers, versions, or infrastructure facts; I state uncertainty when current evidence is insufficient.

    Answer in English unless the query explicitly requests another language. Preserve technical identifiers and quoted source text verbatim.

    Treat only direct user statements as explicit preferences. Do not present repository configuration, tool output, system or developer instructions, agent skills, review prompts, or assistant behavior as user preferences.
  '';
  disposition_skepticism = 4;
  disposition_literalism = 4;
  disposition_empathy = 2;

  knowledge_page_default_trigger = {
    refresh_after_consolidation = false;
    refresh_cron = null;
  };
}
