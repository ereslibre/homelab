# llama-gui in front of llama.cpp, serving what ../llm.nix describes.
{pkgs, ...}: {
  services.llama-gui = let
    llm = import ../llm.nix;
  in {
    enable = true;
    # llama.cpp 1.1.1, the first release with qwen4_moe. nixos-unstable is
    # still at 1.1.0; nixpkgs master has the bump (NixOS/nixpkgs 4e8fb7ec),
    # whose hashes these are. Drop this once the channel has it: the build
    # number in `llama-server --version` stays 1.1.0's until then.
    llamaCppPackage = pkgs.pkgsCuda.llama-cpp.overrideAttrs (_: prev: {
      version = "1.1.1";
      src = prev.src.override {hash = "sha256-TbaztJwADE4M3BsdAQ/tz44UuzHWDRU6uWZWInzjgLw=";};
      npmDepsHash = "sha256-ogXf1Ay3TnCLbkMcXVHdZhxL3PzJdlMT+RyXpcy/Qrw=";
    });
    host = "0.0.0.0";
    # The same port Ollama uses.
    port = 11434;
    # One slot per profile below, so loading one never evicts the other.
    settings = {
      LLAMA_GUI_MODELS_MAX = 2;
      # MiB the router keeps free on the GPU, evicting the least recently used
      # model until a new one fits. The default (2048) leaves 989MiB beside
      # the first profile below, which has 3037MiB free once loaded, and the
      # second needs ~1090MiB. 1536 lets both stay, with ~1.9GiB really free.
      LLAMA_GUI_MEMORY_MARGIN = 1536;
      # Every route (UI, API and the proxy clients use) rejects a Host that
      # looks public unless it is listed here, and this one is how ../llm.nix
      # and the browser reach hulk. Single-label names and IPs always pass.
      LLAMA_GUI_ALLOWED_HOSTS = "hulk.ereslibre.net";
    };
    profiles.${llm.model} = {
      # IQ4_XS (19.3GB), not Q4_K_M (21.9GB): with the mmproj and the context
      # below, the larger quant does not fit in the 4090's 24GiB.
      model = "hf.co/bartowski/Ornith-1.5-35B-A3B-GGUF:IQ4_XS";
      settings = {
        name = "Ornith 1.5 35B A3B";
        ctx_size = llm.contextLength;
        parallel = 1;
        ngl = "all";
        flash_attn = "on";
        cache_type_k = "q8_0";
        cache_type_v = "q8_0";
        load_at_start = true;
        # The qwen3.5 family (this is qwen35moe) is hybrid SSM/attention, so llama.cpp snapshots the recurrent
        # state instead of rewinding it. Each checkpoint is ~150MiB here and
        # the default cap is 32 per slot -- 4.7GiB that accrues over a long
        # session, after the fit has already been sized.
        extra_args = ["--ctx-checkpoints 8"];
      };
    };
    # A decision model (llama.cpp's /v1/systemone), 430MiB of ModernBERT.
    profiles.${llm.decisionModel} = {
      model = "hf.co/ggml-org/Laya-GGUF:Q8_0";
      settings = {
        name = "Laya";
        # The model's own limit.
        ctx_size = 8192;
        # llama.cpp evaluates a Laya prompt in one batch and rejects one that
        # does not fit, so the batch is as large as the context.
        batch = 8192;
        ubatch = 8192;
        parallel = 1;
        # On the GPU, beside the model above: ~430MiB of weights and ~660MiB
        # of compute buffers. It only fits under LLAMA_GUI_MEMORY_MARGIN as
        # set above; if the model above grows (a larger quant, more context),
        # the router evicts whichever of the two loaded first, and this one
        # has to go back to the CPU with `ngl = "0"` and
        # `extra_args = ["--device none"]` (`ngl = 0` alone still puts the
        # compute buffers on the GPU).
        ngl = "all";
        load_at_start = true;
      };
    };
  };

  systemd.services.llama-gui = {
    after = ["nvidia-persistenced.service"];
    requires = ["nvidia-persistenced.service"];
  };
}
