module VimGolf
  class Config
    class << self
      def path
        xdg? ? File.join(xdg_config_home, "vimgolf") : legacy_path
      end

      def put_path
        xdg? ? File.join(xdg_cache_home, "vimgolf", "put") : "#{legacy_path}/put"
      end

      def save(conf)
        File.open(File.join(path, "config.yaml"), "w") do |f|
          YAML.dump(conf, f)
        end
      end

      def load
        File.open(File.join(path, "config.yaml"), "r") do |f|
          YAML.load(f)
        end
      end

      private

      def legacy_path
        "#{ENV['HOME']}/.vimgolf"
      end

      def default_xdg_config_home
        "#{ENV['HOME']}/.config"
      end

      def xdg_config_home
        non_empty_env("XDG_CONFIG_HOME") || default_xdg_config_home
      end

      def xdg_cache_home
        non_empty_env("XDG_CACHE_HOME") || "#{ENV['HOME']}/.cache"
      end

      def xdg?
        return false if File.exist?(legacy_path)

        !non_empty_env("XDG_CONFIG_HOME").nil? ||
          !non_empty_env("XDG_CACHE_HOME").nil? ||
          File.exist?(File.join(default_xdg_config_home, "vimgolf"))
      end

      def non_empty_env(name)
        val = ENV[name]
        val && !val.strip.empty? ? val : nil
      end
    end
  end
end
