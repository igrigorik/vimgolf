# Run with:
#   bundle exec rails db:seed challenges=40 users=30 entries=20
params = {
  challenges: ENV.fetch("CHALLENGES", 0).to_i,
  users: ENV.fetch("USERS", 0).to_i,
  entries: ENV.fetch("ENTRIES", 0).to_i
}

ARGV.each do |arg|
  next unless arg.include?("=")

  k, v = arg.split("=", 2)
  params[k.to_sym] = v.to_i if params.key?(k.to_sym)
end

users = params[:users].times.map do |i|
  User.create!(
    name: Faker::Name.name,
    nickname: "#{Faker::Internet.username}_#{i}",
    image: "identicon",
    uid: 10_000 + i,
    provider: "github"
  )
end

params[:challenges].times do |i|
  challenge = Challenge.create!(
    title: "#{Faker::Book.title} ##{i}",
    description: "description #{i}",
    diff: "diff #{i}",
    input: "input #{i}",
    input_type: "txt",
    output: "output #{i}",
    output_type: "txt",
    user: users.sample
  )

  params[:entries].times do |j|
    challenge.entries.create!(
      script: "a\ra\na\r\nentries: #{j}\n\r\n",
      created_at: Time.now.utc - (params[:entries] - j).seconds,
      user: users.sample,
      score: Faker::Number.between(from: 2, to: 200)
    )
  end
end
