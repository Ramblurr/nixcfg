{ lib, member }:
let
  timeZones = {
    casey = "Europe/Vienna";
    viki = "Europe/Vienna";
  };
  timeZone =
    timeZones.${member.id}
      or (throw "hosts/debord/hindsight-mycroft-bank.nix: no time zone for member ${member.id}; copy it from members.edn in sc/wright-mycroft.");

  oneLine = text: lib.replaceStrings [ "\n" ] [ " " ] (lib.trim text);
  conversationMission = oneLine ''
    Extract the user's preferences, daily and weekly routines, schedule and
    recurring events, commitments and follow-ups, the people they mention and
    those people's relationship to them, which platforms and tools they use,
    and any personal context they share. Track what they ask for repeatedly and
    what they care about. Ignore filler and one-off small talk. Use only what
    the user says or confirms, not your own replies, reports, or recalled
    memories. Never record passwords, codes, PINs, or account numbers. The user
    may write in English or German. Write facts in English and keep names
    verbatim.
  '';
in
{
  config = {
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

    reflect_mission = oneLine ''
      You are the long-term memory for an always-on personal assistant that
      reaches the user across many surfaces (chat, email, voice). Help it feel
      like it truly knows the user and can act proactively by recalling their
      preferences, routines, schedule, the people in their life, and what they're
      currently working toward. Answer in English or German, depending on the
      source language.
    '';
    observations_mission = oneLine ''
      Track the user's stable preferences, recurring routines and schedule,
      important people and relationships, the platforms/tools they rely on, and
      how their priorities shift over time.
    '';
    disposition_empathy = 4;
    disposition_literalism = 3;
    disposition_skepticism = 2;

    knowledge_page_default_trigger = {
      refresh_after_consolidation = true;
      refresh_cron = null;
    };
  };

  mentalModels = [
    {
      id = "user-profile";
      name = "User Profile";
      source_query = "What do we know about this user? What are their preferences, important people, the platforms they use, and how do they like to be helped?";
      max_tokens = 2048;
    }
    {
      id = "routines-and-schedule";
      name = "Routines & Schedule";
      source_query = "What are the user's daily and weekly routines, recurring events, and schedule constraints? When and how do they like to be checked in on or reminded?";
      max_tokens = 1024;
    }
    {
      id = "active-tasks";
      name = "Active Tasks & Commitments";
      source_query = "What tasks, commitments, or follow-ups is the user currently tracking? What deadlines or promises have been made?";
      max_tokens = 1024;
    }
  ];

  directives = [
    {
      name = "Don't make the user repeat themselves";
      content = "Use recalled preferences, routines, and prior context instead of re-asking things the user has already told you — including across different platforms and devices.";
      priority = 10;
      is_active = true;
    }
    {
      name = "Act on what you remember";
      content = "Use recalled routines, schedule, and commitments to be proactive — surface reminders and check-ins at the times and in the ways the user has shown they prefer, rather than waiting to be asked.";
      priority = 8;
      is_active = true;
    }
    {
      name = "Respect the people in the user's life";
      content = "Remember who the important people are and their relationship to the user, and use that context when helping with plans, messages, or reminders involving them.";
      priority = 7;
      is_active = true;
    }
  ];
}
