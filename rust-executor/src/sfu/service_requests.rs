//! The service side of the contract: [`SfuService::handle`] answers each
//! [`SfuRequest`] with the method of the service that does the work. The
//! requests come through [`super::hub::SfuHub`], which checks the join and
//! resume statements and which connection owns each session first.

use std::sync::Arc;

use super::contract::{
    SfuAnswerOffer, SfuError, SfuIceCandidate, SfuPipeInfo, SfuQualityPreference, SfuReply,
    SfuRequest, SfuResult, SfuResume, SfuRoomRef, SfuSendData, SfuSessionGate,
    SfuSessionPreference, SfuSessionRef, SfuStartRoom,
};
use super::service::SfuService;

impl SfuService {
    /// Answer one request. `authorised` is asked only by a join, under the
    /// room lock, before the join changes the room (see
    /// [`SfuService::call_join`]).
    pub async fn handle(
        self: &Arc<Self>,
        request: SfuRequest,
        authorised: SfuSessionGate,
    ) -> SfuResult {
        match request {
            SfuRequest::StartRoom(SfuStartRoom { room, capacity }) => self
                .start_room(&room.neighbourhood_url, &room.room_name, capacity)
                .await
                .map(SfuReply::Room)
                .map_err(SfuError::from),
            SfuRequest::StopRoom(SfuRoomRef {
                neighbourhood_url,
                room_name,
            }) => self
                .stop_room(&neighbourhood_url, &room_name)
                .await
                .map(SfuReply::Stopped)
                .map_err(SfuError::from),
            SfuRequest::ListRooms => Ok(SfuReply::Rooms(self.list_rooms().await)),
            SfuRequest::Join(join) => self
                .call_join(join, authorised)
                .await
                .map(SfuReply::Session),
            SfuRequest::Leave(s) => self
                .call_leave(
                    &s.room.neighbourhood_url,
                    &s.room.room_name,
                    &s.agent_did,
                    &s.participant_id,
                )
                .await
                .map(SfuReply::Done)
                .map_err(SfuError::from),
            SfuRequest::AnswerServerOffer(SfuAnswerOffer {
                session: s,
                offer_id,
                sdp_answer,
            }) => self
                .call_answer_server_offer(
                    &s.room.neighbourhood_url,
                    &s.room.room_name,
                    &s.agent_did,
                    &s.participant_id,
                    &offer_id,
                    &sdp_answer,
                )
                .await
                .map(SfuReply::Answer),
            SfuRequest::AddIceCandidate(SfuIceCandidate {
                session: s,
                candidate,
            }) => self
                .add_ice_candidate(
                    &s.room.neighbourhood_url,
                    &s.room.room_name,
                    &s.agent_did,
                    &s.participant_id,
                    &candidate,
                )
                .await
                .map(SfuReply::Done)
                .map_err(SfuError::from),
            SfuRequest::RestartIce(s) => self
                .call_restart_ice(
                    &s.room.neighbourhood_url,
                    &s.room.room_name,
                    &s.agent_did,
                    &s.participant_id,
                )
                .await
                .map(SfuReply::Done)
                .map_err(SfuError::from),
            SfuRequest::Resume(SfuResume {
                session:
                    SfuSessionRef {
                        room,
                        agent_did,
                        participant_id,
                    },
                ..
            }) => self
                .call_resume(
                    &room.neighbourhood_url,
                    &room.room_name,
                    &agent_did,
                    &participant_id,
                )
                .await
                .map(SfuReply::Resume),
            SfuRequest::SetQualityPreference(SfuQualityPreference {
                session: s,
                preference,
            }) => self
                .call_set_quality_preference(
                    &s.room.neighbourhood_url,
                    &s.room.room_name,
                    &s.agent_did,
                    &s.participant_id,
                    &preference,
                )
                .await
                .map(SfuReply::Done)
                .map_err(SfuError::from),
            SfuRequest::SendData(SfuSendData {
                session: s,
                channel_label,
                data,
                binary,
            }) => self
                .send_data(
                    &s.room.neighbourhood_url,
                    &s.room.room_name,
                    &s.agent_did,
                    &s.participant_id,
                    &channel_label,
                    data,
                    binary,
                )
                .await
                .map(SfuReply::Done)
                .map_err(SfuError::from),
            SfuRequest::Status => Ok(SfuReply::Status(self.node_status())),
            SfuRequest::CascadeStatus => {
                let neighbourhoods = self.room_neighbourhoods().await;
                let pipes = self
                    .cascade_established_pipes()
                    .await
                    .into_iter()
                    .map(|(room_id, remote_did)| SfuPipeInfo {
                        neighbourhood_url: neighbourhoods.get(&room_id).cloned(),
                        room_id,
                        remote_did,
                    })
                    .collect();
                Ok(SfuReply::CascadePipes(pipes))
            }
            SfuRequest::QualityPreferences => {
                let neighbourhoods = self.participant_neighbourhoods().await;
                let preferences = self
                    .get_quality_preferences()
                    .await
                    .into_iter()
                    .map(|(participant_id, preference)| SfuSessionPreference {
                        neighbourhood_url: neighbourhoods.get(&participant_id).cloned(),
                        participant_id,
                        preference,
                    })
                    .collect();
                Ok(SfuReply::QualityPreferences(preferences))
            }
        }
    }
}
