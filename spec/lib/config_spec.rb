require "cli_helper"
require "tmpdir"

describe VimGolf::Config do
  it "defaults to ~/.vimgolf when neither legacy dir nor XDG env vars are set" do
    Dir.mktmpdir("vimgolf_cfg_") do |home|
      ClimateControl.modify HOME: home, XDG_CONFIG_HOME: nil, XDG_CACHE_HOME: nil do
        expect(described_class.path).to eq(File.join(home, ".vimgolf"))
        expect(described_class.put_path).to eq(File.join(home, ".vimgolf", "put"))
      end

      ClimateControl.modify HOME: home, XDG_CONFIG_HOME: "", XDG_CACHE_HOME: "   " do
        expect(described_class.path).to eq(File.join(home, ".vimgolf"))
        expect(described_class.put_path).to eq(File.join(home, ".vimgolf", "put"))
      end
    end
  end

  it "uses XDG_CONFIG_HOME and XDG_CACHE_HOME when ~/.vimgolf does not exist" do
    Dir.mktmpdir("vimgolf_cfg_") do |tmp|
      home = File.join(tmp, "home")
      xdg_cfg = File.join(tmp, "xdg-config")
      xdg_cache = File.join(tmp, "xdg-cache")
      FileUtils.mkdir_p(home)

      ClimateControl.modify HOME: home, XDG_CONFIG_HOME: xdg_cfg, XDG_CACHE_HOME: xdg_cache do
        expect(described_class.path).to eq(File.join(xdg_cfg, "vimgolf"))
        expect(described_class.put_path).to eq(File.join(xdg_cache, "vimgolf", "put"))
      end

      ClimateControl.modify HOME: home, XDG_CONFIG_HOME: xdg_cfg, XDG_CACHE_HOME: nil do
        expect(described_class.path).to eq(File.join(xdg_cfg, "vimgolf"))
        expect(described_class.put_path).to eq(File.join(home, ".cache", "vimgolf", "put"))
      end

      ClimateControl.modify HOME: home, XDG_CONFIG_HOME: nil, XDG_CACHE_HOME: xdg_cache do
        expect(described_class.path).to eq(File.join(home, ".config", "vimgolf"))
        expect(described_class.put_path).to eq(File.join(xdg_cache, "vimgolf", "put"))
      end
    end
  end

  it "keeps using ~/.vimgolf when it already exists even if XDG vars are set" do
    Dir.mktmpdir("vimgolf_cfg_") do |tmp|
      home = File.join(tmp, "home")
      legacy = File.join(home, ".vimgolf")
      FileUtils.mkdir_p(legacy)

      ClimateControl.modify(
        HOME: home,
        XDG_CONFIG_HOME: File.join(tmp, "xdg-config"),
        XDG_CACHE_HOME: File.join(tmp, "xdg-cache")
      ) do
        expect(described_class.path).to eq(legacy)
        expect(described_class.put_path).to eq(File.join(legacy, "put"))
      end
    end
  end

  it "keeps resolving ~/.config/vimgolf when XDG_CONFIG_HOME is later unset and round-trips YAML" do
    Dir.mktmpdir("vimgolf_cfg_") do |home|
      xdg_dir = File.join(home, ".config", "vimgolf")
      FileUtils.mkdir_p(xdg_dir)

      ClimateControl.modify HOME: home, XDG_CONFIG_HOME: nil, XDG_CACHE_HOME: nil do
        expect(described_class.path).to eq(xdg_dir)
        expect(described_class.put_path).to eq(File.join(home, ".cache", "vimgolf", "put"))

        described_class.save({ "key" => "abcdefghijklmnopqrstuvwxyz012345" })
        expect(File.exist?(File.join(xdg_dir, "config.yaml"))).to be(true)
        expect(described_class.load).to eq({ "key" => "abcdefghijklmnopqrstuvwxyz012345" })
      end
    end
  end

  it "stores setup config and put cache under XDG dirs when XDG env vars are set" do
    Dir.mktmpdir("vimgolf_cfg_") do |tmp|
      home = File.join(tmp, "home")
      xdg_cfg = File.join(tmp, "xdg-config")
      xdg_cache = File.join(tmp, "xdg-cache")
      FileUtils.mkdir_p(home)

      ClimateControl.modify HOME: home, XDG_CONFIG_HOME: xdg_cfg, XDG_CACHE_HOME: xdg_cache do
        VimGolf::CLI.initialize_ui
        expect(VimGolf.ui).to receive(:ask)
          .with("Paste your VimGolf key:")
          .and_return("abcdefghijklmnopqrstuvwxyz012345")

        out = capture_stdout do
          VimGolf::CLI.start(["setup"])
        end

        expect(out).to include("Saved. Happy golfing!")
        expect(File.exist?(File.join(xdg_cfg, "vimgolf", "config.yaml"))).to be(true)
        expect(Dir.exist?(File.join(xdg_cache, "vimgolf", "put"))).to be(true)
        expect(File.exist?(File.join(home, ".vimgolf"))).to be(false)
        expect(described_class.load).to eq({ "key" => "abcdefghijklmnopqrstuvwxyz012345" })
      end
    end
  end
end
