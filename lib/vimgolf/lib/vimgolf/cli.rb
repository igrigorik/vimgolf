module VimGolf

  GOLFDEBUG    = ENV['GOLFDEBUG'].to_sym rescue false
  GOLFHOST     = ENV['GOLFHOST']     || "https://www.vimgolf.com"
  GOLFSHOWDIFF = ENV['GOLFSHOWDIFF']
  GOLFVIM      = ENV['GOLFVIM']      || 'vim'

  class Error
  end

  class RetryException < Exception; end

  class UI
    def debug(*); end
  end

  class << self
    attr_accessor :ui

    def ui
      @ui ||= UI.new
    end
  end

  class CLI < Thor
    include Thor::Actions

    def self.initialize_ui
      return if @ui_initialized
      Thor::Base.shell = VimGolf::CLI::UI
      VimGolf.ui = VimGolf::CLI::UI.new
      @ui_initialized = true
    end

    def self.reset_ui
      return unless @ui_initialized
      Thor::Base.shell = Thor::Shell::Color
      VimGolf.ui = nil
      @ui_initialized = false
    end

    def self.start(*)
      initialize_ui
      super
    end

    desc "version", "print version of Vimgolf client"
    long_desc <<-DESC
    Print version of the Vimgolf client.
    DESC

    def version
      VimGolf.ui.info "Client #{Vimgolf::VERSION}"
    end

    desc "setup", "configure your VimGolf credentials"
    long_desc <<-DESC
    To participate in the challenge please go to vimgolf.com and register an
    account. Once signed in, you will get your API key, which you need to
    setup the command client.

      If you have the key, simply run the setup and paste in your key.
      DESC

    def setup
      VimGolf.ui.info "\nLet's setup your VimGolf key..."
      VimGolf.ui.warn "1) Open vimgolf.com in your browser."
      VimGolf.ui.warn "2) Click \"Sign in\"."
      VimGolf.ui.warn "3) Click \"Sign in with Twitter\" or \"Sign in with Github\"."
      VimGolf.ui.warn "4) Once signed in, copy your key (black box, top right)."

      VimGolf.ui.say ""
      key = VimGolf.ui.ask "Paste your VimGolf key:"

      if key =~ /[\w\d]{32}/
        FileUtils.mkdir_p Config.path
        FileUtils.mkdir_p Config.put_path
        Config.save({'key' => key})

        VimGolf.ui.info "Saved. Happy golfing!"
      else
        VimGolf.ui.error "Invalid key, please double check your key on vimgolf.com"
      end
    end

    desc "put CHALLENGE_ID", "launch vimgolf.com challenge"
    long_desc <<-DESC
    Launch a VimGolf session for the specified challenge ID. To find a currently
    active challenge ID, please visit vimgolf.com!
    DESC

    def put(id)
      FileUtils.mkdir_p Config.put_path
      VimGolf.ui.warn "Downloading Vimgolf challenge: #{id}"
      VimGolf::Challenge.path(Config.put_path)
      challenge = Challenge.new(id)
      challenge.download

      play(challenge)
    end

    desc "local INFILE OUTFILE", "launch local challenge"
    long_desc <<-DESC
    Launch a local VimGolf challenge. A temporary copy of INFILE is made; the original files will not be touched.
    DESC

    def local(infile, outfile)
      # make sure our files are sane
      if !(File.file?(infile) and File.file?(outfile))
        VimGolf.ui.error "INFILE and OUTFILE must exist and be regular files."
        exit 1
      end

      challenge = Challenge.new(infile) # use the filename as id
      challenge.local(infile, outfile)

      play(challenge)
    end

    private

    def play(challenge)
      begin
        challenge.start
        VimGolf.ui.warn "Launching VimGolf session for challenge: #{challenge.id}"
        # -Z         - restricted mode, utilities not allowed
        # -n         - no swap file, memory only editing
        # --noplugin - don't load any plugins, lets be fair!
        # --nofork   - otherwise GOLFVIM=gvim forks and returns immediately
        # -i NONE    - don't load .viminfo (for saved macros and the like)
        # +0         - always start on line 0
        # -u vimrc   - load vimgolf .vimrc to level the playing field
        # -U NONE    - don't load .gvimrc
        # -W logfile - keylog file (overwrites if already exists)
        vimcmd = build_vim_command(challenge)
        debug(vimcmd)
        system(*vimcmd) # assembled as an array, bypasses the shell

        if $?.exitstatus.zero?
          # Vim intentionally writes `<C-C>` (\x03) twice to `-W` in Normal/Insert/Visual
          # modes (vim/vim#11541). Collapse `\x03\x03` pairs back to `\x03` client-side so
          # local and uploaded scores match without altering historical DB display (#224).
          # Neovim writes `<C-C>` once (`src/nvim/input.c`), so skip normalization for nvim.
          raw_log = IO.binread(challenge.log_path)
          normalized_log = vim_executable == "nvim" ? raw_log : raw_log.gsub(/(\x80..)|\x03(\x03)/mn, '\1\2'.b)
          IO.binwrite(challenge.log_path, normalized_log) if normalized_log != raw_log
          log = Keylog.new(normalized_log)

          VimGolf.ui.info "\nHere are your keystrokes:"
          VimGolf.ui.print_log log

          # Handle incorrect solutions
          if !challenge.correct?()
            VimGolf.ui.error "\nUh oh, looks like your entry does not match the desired output."
            VimGolf.ui.error "Your score for this failed attempt was: #{log.score}"
            loop do
              VimGolf.ui.warn "[d] Show diff"
              VimGolf.ui.warn "[r] Retry the current challenge"
              VimGolf.ui.warn "[q] Quit vimgolf"

              case VimGolf.ui.ask_question "Choice> ",
                                  :type      => :warn,
                                  :choices   => [:diff, :retry, :quit]
              when :diff
                VimGolf.ui.warn "Showing vimdiff of your attempt (left) and correct output (right)"
                system(*build_diff_command(challenge))
              when :retry
                VimGolf.ui.warn "Retrying current challenge..."
                raise RetryException
              when :quit
                raise Interrupt
              end
            end
          end

          # Handle correct solutions
          VimGolf.ui.info "\nSuccess! Your output matches. Your score: #{log.score}"

          loop do
            choices = []
            begin
              Config.load # raises error if user hasn't finished setup
              choices = [:w, :x]
              VimGolf.ui.warn "[w] Upload result and retry the challenge"
              VimGolf.ui.warn "[x] Upload result and quit"
            rescue
              choices = [:setup]
              VimGolf.ui.warn "[s] Set up vimgolf.com key to submit result"
            end if challenge.remote
            VimGolf.ui.warn "[r] Do not upload result and retry the challenge"
            VimGolf.ui.warn "[q] Do not upload result and quit"

            case VimGolf.ui.ask_question "Choice> ",
                                :type    => :warn,
                                :choices => choices + [:retry, :quit]
            when :w
              next unless upload?(challenge)
              raise RetryException
            when :x
              next unless upload?(challenge)
              raise Interrupt
            when :setup
              setup
              next # we can hopefully submit this time
            when :retry
              raise RetryException
            when :quit
              raise Interrupt
            end
          end

        else
          error = <<-MSG
	  Uh oh, Vim did not exit properly.
	  Please ensure you can execute 'Vim' from the commandline.
	  If the problem persists, please report the error on github.com/igrigorik/vimgolf
          MSG

          VimGolf.ui.error error
        end

      rescue RetryException => e
        retry
      end

    rescue Interrupt
      VimGolf.ui.info "\nThanks for playing!"
    rescue RuntimeError, Exception => e
      VimGolf.ui.error "Uh oh, something went wrong! Error: #{e}"
      VimGolf.ui.error "If the error persists, please report it to github.com/igrigorik/vimgolf"
    end

    def upload?(challenge)
      VimGolf.ui.warn "Uploading to VimGolf..."

      status = challenge.upload
      if status == :ok
        VimGolf.ui.warn "Uploaded entry."
        VimGolf.ui.warn "View the leaderboard: #{GOLFHOST}/challenges/#{challenge.id}"
      elsif status == :maintenance
        VimGolf.ui.error "VimGolf is briefly in read-only maintenance mode. Please try again in a minute."
        nil
      elsif challenge.last_error && !challenge.last_error.empty?
        VimGolf.ui.error "Uh oh, upload failed: #{challenge.last_error}"
        nil
      else
        VimGolf.ui.error "Uh oh, upload failed. You're not cheating are you? :-)"
        nil
      end
    end

    def vim_executable(vim_args = GOLFVIM.shellsplit)
      File.basename(vim_args.first.to_s)
    end

    def build_vim_command(challenge)
      vim_args = GOLFVIM.shellsplit
      exe = vim_executable(vim_args)

      flags = []
      # Neovim 0.5+ removed -Z (restricted mode); see #304 / #346.
      flags << "-Z" unless exe == "nvim"
      flags.concat(%W[-n --noplugin -i NONE +0 -u #{challenge.vimrc_path} -U NONE -W #{challenge.log_path}])
      flags << "--nofork" if exe == "gvim" || exe == "mvim"

      vim_args + flags + [challenge.work_path]
    end

    def build_diff_command(challenge)
      diff_args =
        if GOLFSHOWDIFF && !GOLFSHOWDIFF.strip.empty?
          GOLFSHOWDIFF.shellsplit
        else
          vim_args = GOLFVIM.shellsplit
          exe = vim_executable(vim_args)
          extra = (exe == "gvim" || exe == "mvim") ? %w[-d -n --nofork] : %w[-d -n]
          vim_args + extra
        end

      diff_args + [challenge.work_path, challenge.output_path]
    end

    def debug(msg)
      p [caller.first, msg] if GOLFDEBUG
    end
  end

end
