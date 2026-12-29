Rails.application.routes.draw do
  get "up" => "rails/health#show", as: :rails_health_check

  match "/auth/:provider/callback", to: "sessions#create", via: [:get, :post]
  delete "/signout", to: "sessions#destroy", as: :signout

  post "/entry", to: "entry#create"
  delete "/entry/:challenge/delete/:entry", to: "entry#destroy", as: :delete_entry
  post "/entry/:challenge/comment/:entry", to: "entry#comment", as: :comment_entry

  resources :challenges do
    member do
      get "user/:username", to: "challenges#user", as: :user, constraints: { username: /[^\/]+/ }
    end
  end

  get "/login", to: "main#oauth"
  get "/feed", to: "main#feed", defaults: { format: "rss" }
  get "/about", to: "main#about"
  get "/recent", to: "main#recent", as: :recent

  post "/account/regenerate_key", to: "users#regenerate_key", as: :regenerate_account_key
  delete "/account", to: "users#destroy", as: :delete_account
  get "/:id/:username", to: "users#show", as: :profile, constraints: { id: /\d+/, username: /[^\/]+/ }

  root to: "main#index"
end
