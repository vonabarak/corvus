{-# LANGUAGE OverloadedStrings #-}

module Corvus.Database.Migrations.V017 (migration) where

import Corvus.Database.Migration
import Database.Persist.Sql (rawExecute)

migration :: Migration
migration = Migration 17 "Index task parent references" $ \_ ->
  rawExecute "CREATE INDEX task_parent_idx ON task(parent)" []
