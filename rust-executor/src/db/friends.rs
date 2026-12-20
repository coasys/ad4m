//! The `friends` table: each agent's friends, one row per (owner, friend). `owner_did` is
//! the managed agent whose friend it is; `NULL` is the main agent, whose DID can change
//! (`identity.rekey`) without moving its rows.

use super::Ad4mDb;

impl Ad4mDb {
    /// Creates `friends`, and adds `owner_did` to a table from before it: rows without one are
    /// the main agent's, as every row was.
    pub(super) fn create_friends_table(conn: &rusqlite::Connection) -> rusqlite::Result<()> {
        conn.execute(
            "CREATE TABLE IF NOT EXISTS friends (
                id INTEGER PRIMARY KEY,
                friend TEXT NOT NULL,
                owner_did TEXT
             )",
            [],
        )?;
        let has_owner = conn
            .prepare("SELECT name FROM pragma_table_info('friends')")?
            .query_map([], |row| row.get::<_, String>(0))?
            .collect::<Result<Vec<_>, _>>()?
            .iter()
            .any(|column| column == "owner_did");
        if !has_owner {
            conn.execute("ALTER TABLE friends ADD COLUMN owner_did TEXT", [])?;
        }
        Ok(())
    }

    /// Adds `friends` to `owner`'s friends (`None`: the main agent's). A friend it has already
    /// stays once.
    pub fn add_friends(&self, owner: Option<&str>, friends: Vec<String>) -> rusqlite::Result<()> {
        let known = self.get_all_friends(owner)?;
        for friend in friends {
            if known.contains(&friend) {
                continue;
            }
            self.conn.execute(
                "INSERT INTO friends (friend, owner_did) VALUES (?1, ?2)",
                rusqlite::params![friend, owner],
            )?;
        }
        Ok(())
    }

    /// Removes `friends` from `owner`'s friends (`None`: the main agent's), and from no one
    /// else's.
    pub fn remove_friends(
        &self,
        owner: Option<&str>,
        friends: Vec<String>,
    ) -> rusqlite::Result<()> {
        for friend in friends {
            self.conn.execute(
                "DELETE FROM friends WHERE friend = ?1 AND owner_did IS ?2",
                rusqlite::params![friend, owner],
            )?;
        }
        Ok(())
    }

    /// `owner`'s friends (`None`: the main agent's), sorted, each once.
    pub fn get_all_friends(&self, owner: Option<&str>) -> rusqlite::Result<Vec<String>> {
        let mut stmt = self
            .conn
            .prepare("SELECT friend FROM friends WHERE owner_did IS ?1")?;
        let mut friends = stmt
            .query_map([owner], |row| row.get(0))?
            .collect::<Result<Vec<String>, _>>()?;
        friends.sort();
        friends.dedup();
        Ok(friends)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn each_agent_has_its_own_friends() {
        let db = Ad4mDb::new(":memory:").unwrap();
        db.add_friends(None, vec!["did:bob".into(), "did:carol".into()])
            .unwrap();
        db.add_friends(Some("did:user"), vec!["did:bob".into(), "did:dave".into()])
            .unwrap();

        assert_eq!(db.get_all_friends(None).unwrap(), ["did:bob", "did:carol"]);
        assert_eq!(
            db.get_all_friends(Some("did:user")).unwrap(),
            ["did:bob", "did:dave"]
        );
        assert!(db.get_all_friends(Some("did:other")).unwrap().is_empty());

        db.remove_friends(Some("did:user"), vec!["did:bob".into()])
            .unwrap();
        assert_eq!(db.get_all_friends(Some("did:user")).unwrap(), ["did:dave"]);
        assert_eq!(db.get_all_friends(None).unwrap(), ["did:bob", "did:carol"]);
    }

    #[test]
    fn a_friend_added_twice_is_kept_once() {
        let db = Ad4mDb::new(":memory:").unwrap();
        db.add_friends(None, vec!["did:bob".into()]).unwrap();
        db.add_friends(None, vec!["did:bob".into()]).unwrap();
        let rows: i64 = db
            .conn
            .query_row("SELECT COUNT(*) FROM friends", [], |row| row.get(0))
            .unwrap();
        assert_eq!(rows, 1);
    }

    #[test]
    fn an_older_friends_table_gets_an_owner_and_keeps_its_rows_for_the_main_agent() {
        let conn = rusqlite::Connection::open_in_memory().unwrap();
        conn.execute_batch(
            "CREATE TABLE friends (id INTEGER PRIMARY KEY, friend TEXT NOT NULL);
             INSERT INTO friends (friend) VALUES ('did:bob');",
        )
        .unwrap();
        Ad4mDb::create_friends_table(&conn).unwrap();
        Ad4mDb::create_friends_table(&conn).unwrap();
        let owner: Option<String> = conn
            .query_row(
                "SELECT owner_did FROM friends WHERE friend = 'did:bob'",
                [],
                |row| row.get(0),
            )
            .unwrap();
        assert_eq!(owner, None);
    }
}
