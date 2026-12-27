# Be sure to restart your server when you modify this file.

# Add new mime types for use in respond_to blocks:
# Mime::Type.register "text/richtext", :rtf
# Mime::Type.register_alias "text/html", :iphone

# Keep :xml registered: Rails 8 does not parse XML request bodies by default
# (DEFAULT_PARSERS only includes :json), and Mime::Type::AcceptList.sort!
# calls Mime[:xml].to_s when clients include text/xml in Accept headers.
# Unregistering :xml caused Mime::Type::InvalidMimeType (406) errors.
