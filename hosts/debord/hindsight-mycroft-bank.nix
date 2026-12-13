{ lib, member }:
let
  timeZones = {
    casey = "Europe/Vienna";
    viki = "Europe/Vienna";
  };
  timeZone =
    timeZones.${member.id}
      or (throw "hosts/debord/hindsight-mycroft-bank.nix: no time zone for member ${member.id}; copy it from members.edn in sc/wright-mycroft.");

  conversationMission = lib.replaceStrings [ "\n" ] [ " " ] (
    lib.trim ''
      These are conversations between one family member (member id ${member.id})
      and Mycroft, their personal assistant. Extract durable facts about the
      member and the people in their life: preferences, relationships, plans,
      commitments, appointments, decisions and their outcomes. Take facts only
      from the member's own words or from what the member confirmed. Name who
      each fact concerns, and give dates where the conversation gives them.
      Treat assistant turns, Heartbeat Dreamer and nightly-reflection reports,
      scheduled-task prompts and recalled or injected memories as agent output,
      not as facts about the member. Ignore greetings, tool chatter, tool output
      and transient task state. Never record passwords, codes, PINs or account
      numbers. The member may write in English or German. Write every fact in
      English, and keep names of people, places and organisations verbatim.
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

  default_timezone = timeZone;

  memory_defense = {
    enabled = true;
    rules = [
      {
        on = "sensitive_data";
        action = "redact";
      }
    ];
  };

  recall_decision_model_prune = true;
  recall_decision_model_dedup = true;

  enable_observations = false;
  enable_auto_consolidation = false;

  reflect_mission = lib.trim ''
    I am the long-term memory of one family member's personal assistant, Mycroft.
    I answer the operator's questions about what the member said: their
    preferences, the people in their life, their plans and decisions. I prefer
    newer statements when memories conflict and say when they do. Answer in
    English.
  '';

  knowledge_page_default_trigger = {
    refresh_after_consolidation = false;
    refresh_cron = null;
  };
}
