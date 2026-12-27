require "cli_helper"
require "tmpdir"
require "webmock/rspec"

WebMock.disable_net_connect!

TESTDATA = File.join(File.dirname(__FILE__), 'testdata')
MOCK_VIM = File.join(File.dirname(__FILE__), 'mock_bin', 'mock_vim.rb')
MOCK_DIFF = File.join(File.dirname(__FILE__), 'mock_bin', 'mock_diff.rb')

class String
  def strip_heredoc
    gsub(/^#{scan(/^[ \t]*(?=\S)/).min}/, "".freeze)
  end
end

describe VimGolf do
  it "provides VimGolf errors" do
    expect(VimGolf::Error).to be
  end

  it "sets up VimGolf.ui" do
    expect(VimGolf.ui).to be_an(VimGolf::UI)
    capture_stdout do
      VimGolf::CLI.start(["help"])
    end
    expect(VimGolf.ui).to be_an(VimGolf::CLI::UI)
  end

  it "sets up VimGolf.ui when initialize_ui explicitly called" do
    expect(VimGolf.ui).to be_an(VimGolf::UI)
    VimGolf::CLI.initialize_ui
    expect(VimGolf.ui).to be_an(VimGolf::CLI::UI)
  end

  it "provides a help prompt" do
    out = capture_stdout do
      VimGolf::CLI.start(["help"])
    end

    expect(out).to include("setup")
    expect(out).to include("launch")
  end

  it "runs 'vimgolf setup'" do
    ClimateControl.modify HOME: '/home/myuser', XDG_CONFIG_HOME: nil, XDG_CACHE_HOME: nil do
      VimGolf::CLI.initialize_ui
      expect(VimGolf.ui).to receive(:ask)
        .with("Paste your VimGolf key:")
        .and_return('abcdefghijklmnopqrstuvwxyz012345')
      expect(FileUtils).to receive(:mkdir_p).with('/home/myuser/.vimgolf')
      expect(FileUtils).to receive(:mkdir_p).with('/home/myuser/.vimgolf/put')
      expect(VimGolf::Config).to receive(:save)
        .with({ 'key' => 'abcdefghijklmnopqrstuvwxyz012345' })

      out = capture_stdout do
        VimGolf::CLI.start(['setup'])
      end
      expect(out).to include('Saved. Happy golfing!')
    end
  end

  it "runs 'vimgolf setup' with incorrect key" do
    ClimateControl.modify HOME: '/home/myuser', XDG_CONFIG_HOME: nil, XDG_CACHE_HOME: nil do
      VimGolf::CLI.initialize_ui
      expect(VimGolf.ui).to receive(:ask)
        .with("Paste your VimGolf key:")
        .and_return('bogus-key')

      out = capture_stdout and_stderr: true do
        VimGolf::CLI.start(['setup'])
      end
      expect(out).to include('Invalid key, please double check your key on vimgolf.com')
    end
  end

  it "runs 'vimgolf version'" do
    out = capture_stdout do
      VimGolf::CLI.start(['version'])
    end

    expect(out).to match(/^Client \d+(\.\d+)+$/)
  end

  it "runs 'vimgolf local'" do
    Dir.mktmpdir('vimgolf_test_') do |tmpdir|
      ClimateControl.modify HOME: tmpdir do
        VimGolf::CLI.initialize_ui
        stub_const('VimGolf::CLI::GOLFVIM', "#{RbConfig.ruby} #{MOCK_VIM}")

        expect(VimGolf.ui).to receive(:ask_question)
          .with('Choice> ', type: :warn, choices: [:retry, :quit])
          .and_return(:quit)

        out = capture_stdout do
          VimGolf::CLI.start(
            [
              'local',
              File.join(TESTDATA, 'input.txt'),
              File.join(TESTDATA, 'output.txt')
            ]
          )
        end

        expect(out).to include <<-EDQ.strip_heredoc
          Here are your keystrokes:
          7<C-A>atest<Home>Bill <Esc>ZZ

          Success! Your output matches. Your score: 16
        EDQ
      end
    end
  end

  it "runs 'vimgolf local' with incorrect output and shows diff" do
    Dir.mktmpdir('vimgolf_test_') do |tmpdir|
      ClimateControl.modify HOME: tmpdir do
        VimGolf::CLI.initialize_ui
        stub_const('VimGolf::CLI::GOLFVIM', "#{RbConfig.ruby} #{MOCK_VIM}")
        stub_const('VimGolf::CLI::GOLFSHOWDIFF', "#{RbConfig.ruby} #{MOCK_DIFF} -u")

        expect(VimGolf.ui).to receive(:ask_question)
          .with('Choice> ', type: :warn, choices: [:diff, :retry, :quit])
          .and_return(:diff, :quit)

        out = capture_stdout and_stderr: true do
          VimGolf::CLI.start(
            [
              'local',
              File.join(TESTDATA, 'input.txt'),
              File.join(TESTDATA, 'mismatch.txt')
            ]
          )
        end

        expect(out).to include <<-EDQ.strip_heredoc
          Here are your keystrokes:
          7<C-A>atest<Home>Bill <Esc>ZZ

          Uh oh, looks like your entry does not match the desired output.
          Your score for this failed attempt was: 16
          [d] Show diff
          [r] Retry the current challenge
          [q] Quit vimgolf
          Showing vimdiff of your attempt (left) and correct output (right)
          [d] Show diff
          [r] Retry the current challenge
          [q] Quit vimgolf

          Thanks for playing!
        EDQ

        expect(File.read(File.join(tmpdir, 'diff-output.txt'))).to include <<-EDQ.strip_heredoc
          @@ -1 +1 @@
          -Bill nye  says 010test
          +Naomi nye  says 008testing
        EDQ
      end
    end
  end

  it "runs 'vimgolf put'" do
    Dir.mktmpdir('vimgolf_test_') do |tmpdir|
      ClimateControl.modify HOME: tmpdir do
        FileUtils.mkdir_p(File.join(tmpdir, '.vimgolf'))
        File.write(
          File.join(tmpdir, '.vimgolf', 'config.yaml'),
          "---\nkey: abcdefghijklmnopqrstuvwxyz012345\n"
        )
        VimGolf::CLI.initialize_ui
        stub_const('VimGolf::CLI::GOLFVIM', "#{RbConfig.ruby} #{MOCK_VIM}")

        get_req = stub_request(:get, "#{VimGolf::GOLFHOST}/challenges/8v90deadbeef000012345678.json")
                  .to_return(
                    status: 200,
                    headers: { content_type: 'application/json' },
                    body: {
                      in: {
                        'data' => "nye  says 001\n",
                        'type' => 'txt'
                      },
                      out: {
                        'data' => "Bill nye  says 010test\n",
                        'type' => 'txt'
                      },
                      client: Vimgolf::VERSION
                    }.to_json
                  )
        post_req = stub_request(:post, "#{VimGolf::GOLFHOST}/entry.json")
                   .with(
                     body: URI.encode_www_form(
                       {
                         challenge_id: '8v90deadbeef000012345678',
                         apikey: 'abcdefghijklmnopqrstuvwxyz012345',
                         entry: "7\x01atest\x80khBill \x1b\x80\xfdaZZ"
                       }
                     ),
                     headers: { accept: 'application/json' }
                   ).to_return(
                     status: 200,
                     headers: { content_type: 'application/json' },
                     body: { status: 'ok' }.to_json
                   )

        expect(VimGolf.ui).to receive(:ask_question)
          .with('Choice> ', type: :warn, choices: [:w, :x, :retry, :quit])
          .and_return(:x)

        out = capture_stdout do
          VimGolf::CLI.start(['put', '8v90deadbeef000012345678'])
        end

        expect(get_req).to have_been_requested
        expect(post_req).to have_been_requested

        expect(out).to include <<-EDQ.strip_heredoc
          Downloading Vimgolf challenge: 8v90deadbeef000012345678
          Launching VimGolf session for challenge: 8v90deadbeef000012345678

          Here are your keystrokes:
          7<C-A>atest<Home>Bill <Esc>ZZ

          Success! Your output matches. Your score: 16
          [w] Upload result and retry the challenge
          [x] Upload result and quit
          [r] Do not upload result and retry the challenge
          [q] Do not upload result and quit
          Uploading to VimGolf...
          Uploaded entry.
          View the leaderboard: #{VimGolf::GOLFHOST}/challenges/8v90deadbeef000012345678

          Thanks for playing!
        EDQ
      end
    end
  end

  it "runs 'vimgolf put' with client version mismatch" do
    Dir.mktmpdir('vimgolf_test_') do |tmpdir|
      ClimateControl.modify HOME: tmpdir do
        VimGolf::CLI.initialize_ui
        get_req = stub_request(:get, "#{VimGolf::GOLFHOST}/challenges/8v90deadbeef000012345678.json")
                  .to_return(
                    status: 200,
                    headers: { content_type: 'application/json' },
                    body: {
                      in: {
                        'data' => "nye  says 001\n",
                        'type' => 'txt'
                      },
                      out: {
                        'data' => "Bill nye  says 010test\n",
                        'type' => 'txt'
                      },
                      client: '0.1'
                    }.to_json
                  )

        out = capture_stdout and_stderr: true do
          begin
            VimGolf::CLI.start(['put', '8v90deadbeef000012345678'])
          rescue StandardError => e
            expect(e.message).to match(
              "Uh oh, couldn't download or parse challenge, " \
              "please verify your challenge id & client version."
            )
          end
        end

        expect(get_req).to have_been_requested

        expect(out).to include <<-EDQ.strip_heredoc
          Downloading Vimgolf challenge: 8v90deadbeef000012345678
          Client version mismatch. Installed: #{Vimgolf::VERSION}, Required: 0.1.
          \t gem install vimgolf
        EDQ
      end
    end
  end

  it "collapses doubled <C-C> pairs from Vim -W logs without collapsing single <C-C>" do
    cases = [
      ["i\x03\x03ZZ".b, "i\x03ZZ".b, "i<C-C>ZZ", 4],
      ["i\x03\x03\x03\x03ZZ".b, "i\x03\x03ZZ".b, "i<C-C><C-C>ZZ", 5],
      [":foo\x03ZZ".b, ":foo\x03ZZ".b, ":foo<C-C>ZZ", 7],
      ["\x80\xfc\x03\x03ZZ".b, "\x80\xfc\x03\x03ZZ".b, "<S-C-C>ZZ", 3],
      ["\x80\xfd\x0a\x03\x03ZZ".b, "\x80\xfd\x0a\x03ZZ".b, "<S-F5><C-C>ZZ", 4]
    ]

    cases.each do |raw_log, expected_upload, expected_display, expected_score|
      Dir.mktmpdir('vimgolf_ctrlc_') do |tmpdir|
        ClimateControl.modify HOME: tmpdir do
          FileUtils.mkdir_p(File.join(tmpdir, '.vimgolf'))
          File.write(
            File.join(tmpdir, '.vimgolf', 'config.yaml'),
            "---\nkey: abcdefghijklmnopqrstuvwxyz012345\n"
          )

          fake_vim = File.join(tmpdir, 'fake_vim.rb')
          File.write(fake_vim, <<~RUBY)
            log_path = ARGV[ARGV.index('-W') + 1]
            work_path = ARGV.last
            File.write(work_path, "out\\n")
            IO.binwrite(log_path, #{raw_log.inspect}.b)
          RUBY

          VimGolf::CLI.initialize_ui
          stub_const('VimGolf::CLI::GOLFVIM', "#{RbConfig.ruby} #{fake_vim}")

          stub_request(:get, "#{VimGolf::GOLFHOST}/challenges/8v90deadbeef000012345678.json")
            .to_return(
              status: 200,
              headers: { content_type: 'application/json' },
              body: {
                in: { 'data' => "in\n", 'type' => 'txt' },
                out: { 'data' => "out\n", 'type' => 'txt' },
                client: Vimgolf::VERSION
              }.to_json
            )
          post_req = stub_request(:post, "#{VimGolf::GOLFHOST}/entry.json")
                     .with(
                       body: URI.encode_www_form(
                         {
                           challenge_id: '8v90deadbeef000012345678',
                           apikey: 'abcdefghijklmnopqrstuvwxyz012345',
                           entry: expected_upload
                         }
                       ),
                       headers: { accept: 'application/json' }
                     ).to_return(
                       status: 200,
                       headers: { content_type: 'application/json' },
                       body: { status: 'ok' }.to_json
                     )

          expect(VimGolf.ui).to receive(:ask_question)
            .with('Choice> ', type: :warn, choices: [:w, :x, :retry, :quit])
            .and_return(:x)

          out = capture_stdout do
            VimGolf::CLI.start(['put', '8v90deadbeef000012345678'])
          end

          expect(post_req).to have_been_requested
          expect(out).to include("Here are your keystrokes:\n#{expected_display}\n")
          expect(out).to include("Your score: #{expected_score}")
        end
      end
    end
  end

  it "builds vim command properly for vim, nvim, gvim, and mvim" do
    cli = VimGolf::CLI.new
    challenge = double(
      'challenge',
      vimrc_path: '/tmp/vimgolf.vimrc',
      log_path: '/tmp/golf.log',
      work_path: '/tmp/work.txt'
    )

    stub_const('VimGolf::CLI::GOLFVIM', 'vim')
    vim_cmd = cli.send(:build_vim_command, challenge)
    expect(vim_cmd).to include('-Z')
    expect(vim_cmd).not_to include('--nofork')
    expect(vim_cmd.last).to eq('/tmp/work.txt')

    ['nvim', '/opt/homebrew/bin/nvim', 'nvim --clean'].each do |nvim|
      stub_const('VimGolf::CLI::GOLFVIM', nvim)
      cmd = cli.send(:build_vim_command, challenge)
      expect(cmd).not_to include('-Z')
      expect(cmd).not_to include('--nofork')
      expect(cmd.last).to eq('/tmp/work.txt')
    end

    ['/usr/bin/gvim', 'mvim'].each do |gui|
      stub_const('VimGolf::CLI::GOLFVIM', gui)
      cmd = cli.send(:build_vim_command, challenge)
      expect(cmd).to include('-Z')
      expect(cmd).to include('--nofork')
      expect(cmd.last).to eq('/tmp/work.txt')
    end
  end

  it "builds diff command from GOLFVIM by default and honors GOLFSHOWDIFF" do
    cli = VimGolf::CLI.new
    challenge = double(
      'challenge',
      work_path: '/tmp/work.txt',
      output_path: '/tmp/output.txt'
    )

    stub_const('VimGolf::CLI::GOLFSHOWDIFF', nil)
    stub_const('VimGolf::CLI::GOLFVIM', '/opt/homebrew/bin/nvim')
    expect(cli.send(:build_diff_command, challenge)).to eq(
      ['/opt/homebrew/bin/nvim', '-d', '-n', '/tmp/work.txt', '/tmp/output.txt']
    )

    stub_const('VimGolf::CLI::GOLFVIM', '/usr/bin/gvim')
    expect(cli.send(:build_diff_command, challenge)).to eq(
      ['/usr/bin/gvim', '-d', '-n', '--nofork', '/tmp/work.txt', '/tmp/output.txt']
    )

    stub_const('VimGolf::CLI::GOLFSHOWDIFF', 'diff -u')
    expect(cli.send(:build_diff_command, challenge)).to eq(
      ['diff', '-u', '/tmp/work.txt', '/tmp/output.txt']
    )
  end

  it "omits -Z and preserves literal <C-C> pairs when GOLFVIM is nvim" do
    Dir.mktmpdir('vimgolf_nvim_') do |tmpdir|
      ClimateControl.modify HOME: tmpdir do
        FileUtils.mkdir_p(File.join(tmpdir, '.vimgolf'))
        File.write(
          File.join(tmpdir, '.vimgolf', 'config.yaml'),
          "---\nkey: abcdefghijklmnopqrstuvwxyz012345\n"
        )

        bin_dir = File.join(tmpdir, 'bin')
        FileUtils.mkdir_p(bin_dir)
        fake_nvim = File.join(bin_dir, 'nvim')
        args_file = File.join(tmpdir, 'args.txt')
        File.write(fake_nvim, <<~RUBY)
          #!#{RbConfig.ruby}
          File.write(#{args_file.inspect}, ARGV.join("\\n"))
          log_path = ARGV[ARGV.index('-W') + 1]
          work_path = ARGV.last
          File.write(work_path, "out\\n")
          IO.binwrite(log_path, "i\\x03\\x03ZZ".b)
        RUBY
        File.chmod(0o755, fake_nvim)

        VimGolf::CLI.initialize_ui
        stub_const('VimGolf::CLI::GOLFVIM', fake_nvim)

        stub_request(:get, "#{VimGolf::GOLFHOST}/challenges/8v90deadbeef000012345678.json")
          .to_return(
            status: 200,
            headers: { content_type: 'application/json' },
            body: {
              in: { 'data' => "in\n", 'type' => 'txt' },
              out: { 'data' => "out\n", 'type' => 'txt' },
              client: Vimgolf::VERSION
            }.to_json
          )
        post_req = stub_request(:post, "#{VimGolf::GOLFHOST}/entry.json")
                   .with(
                     body: URI.encode_www_form(
                       {
                         challenge_id: '8v90deadbeef000012345678',
                         apikey: 'abcdefghijklmnopqrstuvwxyz012345',
                         entry: "i\x03\x03ZZ".b
                       }
                     ),
                     headers: { accept: 'application/json' }
                   ).to_return(
                     status: 200,
                     headers: { content_type: 'application/json' },
                     body: { status: 'ok' }.to_json
                   )

        expect(VimGolf.ui).to receive(:ask_question)
          .with('Choice> ', type: :warn, choices: [:w, :x, :retry, :quit])
          .and_return(:x)

        out = capture_stdout do
          VimGolf::CLI.start(['put', '8v90deadbeef000012345678'])
        end

        expect(File.read(args_file).split("\n")).not_to include('-Z')
        expect(post_req).to have_been_requested
        expect(out).to include("Here are your keystrokes:\ni<C-C><C-C>ZZ\n")
        expect(out).to include("Your score: 5")
      end
    end
  end

  it "displays server error message when upload fails with an error reason" do
    Dir.mktmpdir('vimgolf_upload_err_') do |tmpdir|
      ClimateControl.modify HOME: tmpdir do
        FileUtils.mkdir_p(File.join(tmpdir, '.vimgolf'))
        File.write(
          File.join(tmpdir, '.vimgolf', 'config.yaml'),
          "---\nkey: abcdefghijklmnopqrstuvwxyz012345\n"
        )
        VimGolf::CLI.initialize_ui
        stub_const('VimGolf::CLI::GOLFVIM', "#{RbConfig.ruby} #{MOCK_VIM}")

        stub_request(:get, "#{VimGolf::GOLFHOST}/challenges/8v90deadbeef000012345678.json")
          .to_return(
            status: 200,
            headers: { content_type: 'application/json' },
            body: {
              in: { 'data' => "nye  says 001\n", 'type' => 'txt' },
              out: { 'data' => "Bill nye  says 010test\n", 'type' => 'txt' },
              client: Vimgolf::VERSION
            }.to_json
          )
        post_req = stub_request(:post, "#{VimGolf::GOLFHOST}/entry.json")
                   .to_return(
                     status: 400,
                     headers: { content_type: 'application/json' },
                     body: {
                       status: 'failed',
                       error: "Invalid VimGolf API key — sign in on vimgolf.com and run 'vimgolf setup'"
                     }.to_json
                   )

        expect(VimGolf.ui).to receive(:ask_question)
          .with('Choice> ', type: :warn, choices: [:w, :x, :retry, :quit])
          .and_return(:x, :quit)

        out = capture_stdout and_stderr: true do
          VimGolf::CLI.start(['put', '8v90deadbeef000012345678'])
        end

        expect(post_req).to have_been_requested
        expect(out).to include("Uh oh, upload failed: Invalid VimGolf API key")
        expect(out).not_to include("You're not cheating are you?")
      end
    end
  end
end

WebMock.allow_net_connect!
