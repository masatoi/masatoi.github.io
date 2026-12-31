# Give every post a plain-text `summary` taken from its opening paragraph, and use
# it as the description when the front matter leaves that blank. Very short
# paragraphs (a lone link, an Advent Calendar notice) are passed over.
#
# Jekyll's own excerpt does not work here: posts start with
# `{% include JB/setup %}`, so the text before the first blank line is empty.
require "cgi"

module PostSummary
  MIN_LENGTH = 35
  MAX_LENGTH = 160

  def self.extract(html)
    paragraphs = html.scan(%r!<p(?:\s[^>]*)?>(.*?)</p>!m)
      .map { |(inner)| CGI.unescapeHTML(inner.gsub(%r!<[^>]+>!, "")).gsub(%r!\s+!, " ").strip }
      .reject(&:empty?)
    text = paragraphs.find { |paragraph| paragraph.length >= MIN_LENGTH } || paragraphs.first
    return if text.nil?

    text = "#{text[0, MAX_LENGTH - 1]}…" if text.length > MAX_LENGTH
    CGI.escapeHTML(text)
  end
end

Jekyll::Hooks.register :posts, :post_convert do |post|
  post.data["summary"] = PostSummary.extract(post.content)
  post.data["description"] = post.data["summary"] if post.data["description"].to_s.strip.empty?
end
