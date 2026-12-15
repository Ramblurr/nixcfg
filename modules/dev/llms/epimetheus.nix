{
  apiUrl,
  bankId,
  tag,
}:
{
  inherit apiUrl bankId;
  constantTags = [
    tag
    "harness:pi"
  ];
  observationScopes = [ [ tag ] ];
  autoRetainEnabled = true;
  retainSessionsByDefault = true;
  autoFlushSessionOn = [
    "switch"
    "fork"
    "reload"
    "compact"
  ];
  autoFlushPendingOn = [
    "startup"
    "quit"
  ];
  retainContent = {
    assistant = [ "text" ];
    user = [ "text" ];
    toolResult = [ ];
  };
  autoRecallEnabled = true;
  autoRecallTypes = [
    "world"
    "experience"
  ];
  autoRecallBudget = "low";
  maxRecallTokens = 800;
}
