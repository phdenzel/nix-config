{config, ...}: {
  programs.codex = {
    enable = true;
    mutableSettings = true;
    profiles.ollama = {
      model_provider = "ollama";
      model =
        if config.ollama-models.light
        then "qwen3.5:9b-q8_0"
        else "qwen3.6:35b-a3b-coding";
    };
  };
}
