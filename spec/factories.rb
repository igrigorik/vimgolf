FactoryBot.define do
  factory :challenge do
    title { "test" }
    description { "test" }
    input { "a" }
    input_type { "txt" }
    output { "b" }
    output_type { "txt" }
    diff { "c" }
    user
  end

  factory :entry do
    script { "abc" }
    created_at { Time.now.utc }
    user
    score { Faker::Number.between(from: 1, to: 20) }
  end

  factory :user, aliases: [:owner] do
    name { Faker::Name.name }
    sequence(:nickname) { |n| "#{Faker::Internet.username}_#{n}" }
    image { "identicon" }
    sequence(:uid) { |n| 100_000 + n }
    provider { "github" }
  end
end
