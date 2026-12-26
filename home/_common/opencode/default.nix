{
  pkgs,
  config,
  lib,
  ...
}: {
  programs.opencode = {
    enable = true;
    mutableSettings = true;
    extraPackages = with pkgs; [
      bun
      nodejs
    ];
    settings = {
      autoupdate = false;
      share = "disabled";
      provider.ollama = {
        npm = "@ai-sdk/openai-compatible";
        name = "Ollama";
        options.baseURL = "http://127.0.0.1:11434/v1";
        models = lib.genAttrs (
          if config.ollama-models.light
          then [
            "qwen3.5:9b-q8_0"
            "gemma4:12b"
            "qwen3-vl:8b"
          ]
          else [
            "qwen3.6:35b-a3b-coding"
            "qwen3.8:27b-q8_0"
            "gemma4:12b"
            "qwen3-vl:30b-a3b-instruct"
          ]
        ) (_: {});
      };
    };
  };
}
