//! Single-write adapters, including MCP and harness tools: one op through mutate.
//! Keep the tools' typed results while sharing validation, staging and effect tracking.
use super::*;
use crate::agent::AgentContext;
use crate::perspectives::perspective_instance::PerspectiveInstance;
use serde_json::Map;

async fn one(
    perspective: &mut PerspectiveInstance,
    agent: &AgentContext,
    op: MutateOp,
    batch: Option<String>,
) -> Result<mutate::Mutated, InstanceError> {
    // Tool providers nest several futures; bound both the frame size and trait checking.
    let write: futures::future::BoxFuture<'_, _> = Box::pin(mutate::mutate_validated(
        perspective,
        agent,
        vec![op],
        batch,
        false,
    ));
    let mut results = write.await.map_err(|error| error.error)?;
    Ok(results.remove(0))
}

pub async fn create(
    perspective: &mut PerspectiveInstance,
    agent: &AgentContext,
    params: InstanceCreate,
) -> Result<InstanceCreated, InstanceError> {
    let result = one(
        perspective,
        agent,
        MutateOp::Create {
            class: params.class_name,
            id: params.base_uri,
            values: params.properties.unwrap_or_default(),
            parent: params
                .parent
                .filter(|id| !id.trim().is_empty())
                .map(|id| ParentRef::Contained { id }),
        },
        params.batch_id,
    )
    .await?;
    Ok(InstanceCreated {
        class_name: result.class_name,
        base_uri: result.id,
        properties_set: result.details.properties,
        collections_set: result.details.collections,
        parent: result.details.parent,
    })
}

pub async fn update(
    perspective: &mut PerspectiveInstance,
    agent: &AgentContext,
    params: InstanceUpdate,
) -> Result<InstanceUpdated, InstanceError> {
    let result = one(
        perspective,
        agent,
        MutateOp::Update {
            class: params.class_name,
            id: params.base_uri,
            set: params.properties,
            add: Default::default(),
            remove: Default::default(),
        },
        params.batch_id,
    )
    .await?;
    Ok(InstanceUpdated {
        class_name: result.class_name,
        base_uri: result.id,
        updated_properties: result.details.properties,
    })
}

pub async fn remove(
    perspective: &mut PerspectiveInstance,
    agent: &AgentContext,
    params: InstanceRemove,
) -> Result<InstanceRemoved, InstanceError> {
    let result = one(
        perspective,
        agent,
        MutateOp::Delete {
            class: params.class_name,
            id: params.base_uri,
        },
        params.batch_id,
    )
    .await?;
    Ok(InstanceRemoved {
        class_name: result.class_name,
        base_uri: result.id,
        links_removed: result.details.links_removed,
    })
}

// Resolve the canonical collection spelling for the tool's result before writing.
async fn collection_name(
    perspective: &PerspectiveInstance,
    class: &str,
    name: &str,
    item: &str,
    remove: bool,
) -> Result<String, InstanceError> {
    let (class_name, shape) = resolve_writable_class(perspective, class).await?;
    let infos = class_properties(&shape);
    Ok(
        validate::resolve_collection(&class_name, &infos, name, item, remove)
            .map_err(|error| InstanceError::Validation {
                class_name,
                errors: vec![error],
            })?
            .name()
            .to_string(),
    )
}

pub async fn add_to_collection(
    perspective: &mut PerspectiveInstance,
    agent: &AgentContext,
    params: InstanceAddToCollection,
) -> Result<CollectionItemAdded, InstanceError> {
    let collection = collection_name(
        perspective,
        &params.class_name,
        &params.collection,
        &params.item_uri,
        false,
    )
    .await?;
    let result = one(
        perspective,
        agent,
        MutateOp::Update {
            class: params.class_name,
            id: params.base_uri,
            set: Map::new(),
            add: [(collection.clone(), vec![params.item_uri.clone()])]
                .into_iter()
                .collect(),
            remove: Default::default(),
        },
        params.batch_id,
    )
    .await?;
    Ok(CollectionItemAdded {
        class_name: result.class_name,
        base_uri: result.id,
        collection,
        item_uri: params.item_uri,
        links_added: result.details.links_added,
        already_member: result.details.already_member,
    })
}

pub async fn remove_from_collection(
    perspective: &mut PerspectiveInstance,
    agent: &AgentContext,
    params: InstanceRemoveFromCollection,
) -> Result<CollectionItemRemoved, InstanceError> {
    let collection = collection_name(
        perspective,
        &params.class_name,
        &params.collection,
        &params.item_uri,
        true,
    )
    .await?;
    let result = one(
        perspective,
        agent,
        MutateOp::Update {
            class: params.class_name,
            id: params.base_uri,
            set: Map::new(),
            add: Default::default(),
            remove: [(collection.clone(), vec![params.item_uri.clone()])]
                .into_iter()
                .collect(),
        },
        params.batch_id,
    )
    .await?;
    Ok(CollectionItemRemoved {
        class_name: result.class_name,
        base_uri: result.id,
        collection,
        item_uri: params.item_uri,
        links_removed: result.details.links_removed,
    })
}
