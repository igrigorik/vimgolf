# Ruby 1.9 doesn't like our fancy string literals without this.
require "cli_helper"

describe VimGolf::Keylog do
  Dir[File.join(File.dirname(__FILE__), 'fixtures', '*')].each do |f|
    it "should parse #{File.basename(f)} logfile" do
      expect { VimGolf::Keylog.new(IO.read(f)).convert }.not_to raise_error
    end

    it "should score #{File.basename(f)} logfile" do
      expect { VimGolf::Keylog.new(IO.read(f)).convert }.not_to raise_error
    end
  end

  it "should correctly parse and count a variety of keycodes" do
    input = "\x01\x09\x1a\x1b\x1c\x1e !09\\\"'()Aa~\x7f\x80KC\x80kd\x80\xffXZZ"
    output = "<C-A><Tab><C-Z><Esc><C-\\><C-^> !09\\\"'()Aa~<C-?><k0><Down><C-@>ZZ"
    log = VimGolf::Keylog.new(input)
    expect(log.convert).to eql(output)
    expect(log.score).to eql(24)
  end

  it "should be resilient to encoding mismatches" do
    text = "Здравствуйте ¡Olé! おはよう \x80\xfdQ\x80\xfeX".force_encoding("UTF-8")
    # .force_encoding CHANGES THE ORIGINAL STRING!
    bytes = text.dup.force_encoding(Encoding::ASCII_8BIT)

    # Sanity check. Different rubies conspiring to mess up the test encodings.
    expect(bytes.encoding).not_to eql(text.encoding)
    # Not testing the actual output, just checking whether encoding matters
    expect(VimGolf::Keylog.new(text).convert).to eql(VimGolf::Keylog.new(bytes).convert)
  end

  it "should treat newline characters literally" do
    # Depending on your parsing strategy, could be a problem
    input = "a\ra\na\r\na\n\r\n"
    output = "a<CR>a<NL>a<CR><NL>a<NL><CR><NL>"

    log = VimGolf::Keylog.new(input)
    expect(log.convert).to eql(output)
  end

  it "should ignore certain non-keystroke keycodes" do
    input = "\x80\xfd\x35\x80\xfdbhello\x80\xfd\x61\x80\xfd\x62 world"
    output = "hello world"

    log = VimGolf::Keylog.new(input)
    expect(log.convert).to eql(output)
    expect(log.score).to eql(11)
  end

  it "should handle unexpected keycodes with a fallback" do
    input = "\x80  hello"
    output = "<20-20>hello"

    log = VimGolf::Keylog.new(input)
    expect(log.convert).to eql(output)
  end

  it "should parse some keycodes differently depending on date submitted" do
    early  = "\x80\xfd\x55\x80\xfd\x56\x80\xfd\x57\x80\xfd\x58\x80\xfd\x2c"
    late   = "\x80\xfd\x54\x80\xfd\x55\x80\xfd\x56\x80\xfd\x57\x80\xfd\x2c"
    output = "<C-Left><C-Right><C-Home><C-End><LeftMouse>"

    expect(VimGolf::Keylog.new(early, Time.utc(2016, 3)).convert).to eql(output)
    expect(VimGolf::Keylog.new(late, Time.utc(2016, 5)).convert).to eql(output)
  end

  it "should ignore Vim 9.x pseudo-keys and map K_ESC / K_S_BS" do
    ignored = "\x80\xfd\x6d\x80\xfd\x64\x80\xfd\x65\x80\xfd\x66\x80\xfd\x6e"
    log = VimGolf::Keylog.new("#{ignored}a\x80\xfd\x69\x80\xfd\x6bZZ")
    expect(log.convert).to eql("a<S-BS><Esc>ZZ")
    expect(log.score).to eql(5)
  end

  it "should combine 0x80 0xfc modifier prefixes with the following keystroke" do
    # Exact case from #382
    ctrl_v = VimGolf::Keylog.new("\x80\xfc\x04VGld=GZZ")
    expect(ctrl_v.convert).to eql("<C-V>Gld=GZZ")
    expect(ctrl_v.score).to eql(8)

    # Multi-modifier, Space, special keys, multi-click mouse, and ignored pseudo-key in between
    expect(VimGolf::Keylog.new("\x80\xfc\x06V").convert).to eql("<C-S-V>")
    expect(VimGolf::Keylog.new("\x80\xfc\x06V").score).to eql(1)
    expect(VimGolf::Keylog.new("\x80\xfc\x02 ").convert).to eql("<S-Space>")
    expect(VimGolf::Keylog.new("\x80\xfc\x04\x80kl").convert).to eql("<C-Left>")
    expect(VimGolf::Keylog.new("\x80\xfc\x04\x0d").convert).to eql("<C-CR>")
    expect(VimGolf::Keylog.new("\x80\xfc\x20\x80\xfd\x2c").convert).to eql("<2-LeftMouse>")
    expect(VimGolf::Keylog.new("\x80\xfc\x04\x80\xfd\x6dV").convert).to eql("<C-V>")
    expect(VimGolf::Keylog.new("\x80\xfc\x04\x80\xfd\x6dV").score).to eql(1)

    # Canonical Vim/Neovim mod_mask_table[] notation (#409): 0x08 = M-, 0x10 = T-
    expect(VimGolf::Keylog.new("\x80\xfc\x08x").convert).to eql("<M-x>")
    expect(VimGolf::Keylog.new("\x80\xfc\x10x").convert).to eql("<T-x>")
    expect(VimGolf::Keylog.new("\x80\xfc\x9ex").convert).to eql("<M-T-C-S-D-x>")
    expect(VimGolf::Keylog.new("\x80\xfc\x9ex").score).to eql(1)
    expect(VimGolf::Keylog.new("\x80\xfc\xa4\x80\xfd\x2c").convert).to eql("<C-2-D-LeftMouse>")
  end

  it "should handle trailing modifier and truncated 0x80 sequences at EOF" do
    expect(VimGolf::Keylog.new("\x80\xfc\x04").convert).to eql("<C->")
    expect(VimGolf::Keylog.new("\x80\xfc\x04").score).to eql(1)
    expect(VimGolf::Keylog.new("ZZ\x80").convert).to eql("ZZ")
    expect(VimGolf::Keylog.new("ZZ\x80").score).to eql(2)
  end

  it "should map shifted function keys around S-F8 and S-F9 accurately" do
    log = VimGolf::Keylog.new("\x80\xfd\x0c\x80\xfd\x0d\x80\xfd\x0e\x80\xfd\x0f")
    expect(log.convert).to eql("<S-F7><S-F8><S-F9><S-F10>")
    expect(log.score).to eql(4)
  end
end
